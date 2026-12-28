using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface InvocationArgumentServices : LambdaCandidateServices, CollectionBuilderLookup
{
    Binder Scope { get; }
    TypeSymbol NormalizeTarget(TypeSymbol type);
    bool IsNaturalValue(ExpressionSyntax expression);
    BoundExpression BindArgument(ArgumentSyntax argument, TypeSymbol? target, RefKind kind);
    bool HasErrors(BoundExpression expression);
    void Forget(ExpressionSyntax expression);
    void RecordTargets(FunctionExpressionSyntax lambda, ImmutableArray<MethodSymbol> methods, int index,
        bool extension, TypeSymbol? receiver, bool pipe, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions);
}

internal static class InvocationArgumentBinding
{
    internal static BoundArgument[] Bind(InvocationArgumentServices host, ImmutableArray<MethodSymbol> methods,
        SeparatedSyntaxList<ArgumentSyntax> arguments, out bool hasErrors, BoundExpression? receiver,
        TypeSymbol? pipe, ImmutableArray<TypeSymbol> explicitTypes)
    {
        hasErrors = false;
        if (arguments.Count == 0)
            return [];

        // A static qualifier never supplies an implicit extension argument.
        if (receiver is BoundTypeExpression)
            receiver = null;
        var inferred = InvocationArgumentInference.Infer(host.Scope, methods, arguments, receiver, pipe, explicitTypes);
        var parameters = TypeParameters(methods);
        var result = new BoundArgument[arguments.Count];
        for (var i = 0; i < arguments.Count; i++)
        {
            var argument = arguments[i];
            var spread = argument?.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken;
            if (argument?.Expression is not { } expression)
            {
                hasErrors = true;
                var error = new BoundErrorExpression(host.Scope.Compilation.ErrorTypeSymbol, null, BoundExpressionReason.ArgumentBindingFailed);
                result[i] = new BoundArgument(error, RefKind.None, null, argument, spread);
                continue;
            }

            var target = InvocationTargetHints.Common(methods, argument, i, arguments.Count, receiver, pipe, out var commonKind);
            var kind = argument.RefKindKeyword.Kind switch
            {
                SyntaxKind.RefKeyword => RefKind.Ref,
                SyntaxKind.OutKeyword => RefKind.Out,
                SyntaxKind.InKeyword => RefKind.In,
                _ => RefKind.None
            };

            if (target is null && CaseName(expression) is { } caseName)
                target = UnionTarget(host, methods, argument, i, receiver, pipe, caseName);

            if (target is null)
            {
                if (expression is FunctionExpressionSyntax ||
                    (expression is IdentifierNameSyntax or MemberAccessExpressionSyntax or GenericNameSyntax && !host.IsNaturalValue(expression)))
                    target = InvocationTargetHints.Callback(methods, argument, i, arguments.Count, receiver, pipe);
                else if (expression is CollectionExpressionSyntax or ArrayExpressionSyntax)
                    target = CollectionTarget(host, methods, argument, i, receiver, pipe);
            }

            target = InvocationTargetHints.Resolve(target, expression, methods.Length == 1, parameters, inferred);
            if (target is null && expression is FunctionExpressionSyntax lambda)
                Record(host, methods, arguments, i, lambda, receiver, pipe, explicitTypes, inferred);

            var bound = host.BindArgument(argument, target, kind);
            var failed = host.HasErrors(bound);
            if (failed && target is not null)
            {
                // A failed hint must not contaminate the natural retry.
                host.Forget(expression);
                var natural = host.BindArgument(argument, null, kind);
                if (!host.HasErrors(natural))
                {
                    bound = natural;
                    failed = false;
                }
            }

            if (failed && bound is not BoundMethodGroupExpression)
                hasErrors = true;
            var name = argument.NameColon?.Name.Identifier.ValueText;
            result[i] = new BoundArgument(bound, kind != RefKind.None ? kind : commonKind,
                string.IsNullOrEmpty(name) ? null : name, argument, spread);
        }
        return result;
    }

    private static void Record(InvocationArgumentServices host, ImmutableArray<MethodSymbol> methods,
        SeparatedSyntaxList<ArgumentSyntax> arguments, int index, FunctionExpressionSyntax lambda,
        BoundExpression? receiver, TypeSymbol? pipe, ImmutableArray<TypeSymbol> explicitTypes,
        Dictionary<TypeParameterSymbol, TypeSymbol> inferred)
    {
        var extension = receiver is not null && methods.All(static method => method.IsExtensionMethod);
        var implicitPipe = pipe is not null && methods.All(static method => !method.IsExtensionMethod);
        var offset = implicitPipe ? 1 : 0;
        var candidates = LambdaCandidates.Filter(host, methods, index + offset, lambda, extension, arguments.Count + offset);
        if (candidates.IsDefaultOrEmpty)
            return;

        // Arity filtering can isolate one generic overload, as in Zip with a result selector.
        if (methods.Length > 1 && candidates.Length == 1)
            inferred = InvocationArgumentInference.Infer(host.Scope, candidates, arguments, receiver, pipe, explicitTypes);
        host.RecordTargets(lambda, candidates, index + offset, extension, pipe ?? receiver?.Type, implicitPipe, inferred);
    }

    private static ImmutableArray<TypeParameterSymbol> TypeParameters(ImmutableArray<MethodSymbol> methods)
    {
        ImmutableArray<TypeParameterSymbol> first = [];
        ImmutableArray<TypeParameterSymbol>.Builder? all = null;
        foreach (var method in methods)
        {
            if (method is null || method.TypeParameters.IsDefaultOrEmpty)
                continue;
            if (first.IsEmpty)
            {
                first = method.TypeParameters;
                continue;
            }
            all ??= first.ToBuilder();
            foreach (var parameter in method.TypeParameters)
            {
                if (all.IndexOf(parameter, 0, all.Count, SymbolEqualityComparer.Default) < 0)
                    all.Add(parameter);
            }
        }
        return all?.ToImmutable() ?? first;
    }

    internal static string? CaseName(ExpressionSyntax expression)
    {
        var syntax = expression is InvocationExpressionSyntax invocation ? invocation.Expression : expression;
        var name = syntax switch
        {
            IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
            MemberBindingExpressionSyntax binding => binding.Name.Identifier.ValueText,
            _ => null
        };
        return string.IsNullOrEmpty(name) ? null : name;
    }

    private static TypeSymbol? UnionTarget(InvocationArgumentServices host, ImmutableArray<MethodSymbol> methods,
        ArgumentSyntax argument, int index, BoundExpression? receiver, TypeSymbol? pipe, string name)
    {
        foreach (var method in methods)
        {
            if (method is null)
                continue;
            var position = InvocationTargetHints.Index(method, argument, index, receiver, pipe);
            if (position < 0)
                continue;
            var type = InvocationTypeInference.ParameterType(method, position, receiver, pipe);
            if (host.NormalizeTarget(type.UnwrapLiteralType() ?? type) is not NamedTypeSymbol named)
                continue;

            // A concrete case cannot supply a target for its siblings.
            if (named.TryGetUnionCase() is { } concrete)
            {
                if (concrete.Name == name)
                    return type;
            }
            else if (named.TryGetUnion() is { } union)
            {
                foreach (var variant in union.Variants)
                {
                    if (variant.Name == name)
                        return type;
                }
            }
        }
        return null;
    }

    private static TypeSymbol? CollectionTarget(InvocationArgumentServices host, ImmutableArray<MethodSymbol> methods,
        ArgumentSyntax argument, int index, BoundExpression? receiver, TypeSymbol? pipe)
    {
        // Keep natural elements for generic enumerable inference even if an earlier
        // overload accepts an array of a wider type (for example Task.WhenAll).
        TypeSymbol? first = null;
        foreach (var method in methods)
        {
            if (method is null || (first is not null && method.TypeParameters.IsDefaultOrEmpty))
                continue;
            var position = InvocationTargetHints.Index(method, argument, index, receiver, pipe);
            if (position < 0)
                continue;
            var type = InvocationTypeInference.ParameterType(method, position, receiver, pipe);
            var plain = type.GetNonNullableType();
            if (plain is ArrayTypeSymbol { IsSZArray: true })
                first ??= plain;
            else if (plain is NamedTypeSymbol named)
            {
                if (!method.TypeParameters.IsDefaultOrEmpty && CollectionElementInference.EnumerableElement(named) is { } item &&
                    InvocationArgumentInference.ContainsAnyTypeParameter(item, method.TypeParameters))
                    return null;
                if (first is null && (DictionaryExpressionBinding.IsCandidate(named) || CollectionBuilderDiscovery.Find(host, named) is not null))
                    first = type;
            }
        }
        return first;
    }
}
