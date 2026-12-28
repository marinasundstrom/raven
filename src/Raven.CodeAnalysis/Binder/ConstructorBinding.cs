using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ConstructorServices : InvocationArgumentServices, ConstructorAccessibility
{
    ImmutableArray<MethodSymbol> Filter(ImmutableArray<MethodSymbol> methods, SeparatedSyntaxList<ArgumentSyntax> arguments);
    bool ValidateConstraints(NamedTypeSymbol type, Location location);
    TypeSymbol? Target(SyntaxNode call);
    bool Compatible(ParameterSymbol parameter, BoundFunctionExpression lambda);
    bool Accessible(MethodSymbol constructor, Location location);
    void ReportUse(MethodSymbol constructor, Location location);
    BoundExpression[] Convert(MethodSymbol constructor, BoundArgument[] arguments, SyntaxNode call);
    BoundObjectInitializer Initialize(NamedTypeSymbol type, ObjectInitializerExpressionSyntax syntax);
    void ReportSuppressed(BoundArgument[] arguments);
    void ClearLambdas(InvocationExpressionSyntax invocation);
}

internal static class ConstructorBinding
{
    internal static BoundExpression Bind(ConstructorServices host, NamedTypeSymbol type,
        InvocationExpressionSyntax invocation, SyntaxNode receiverSyntax, BoundExpression? receiver)
    {
        host.Scope.SemanticModel.AddAvailableImplicitDefaultConstructor(type);
        var arguments = invocation.ArgumentList.Arguments;
        var candidates = host.Filter(ConstructorCandidateLookup.ForBinding(host, type.Constructors), arguments);
        var bound = InvocationArgumentBinding.Bind(host, candidates, arguments, out var failed, null, null, []);
        if (failed)
            return new BoundErrorExpression(type, null, BoundExpressionReason.ArgumentBindingFailed);
        return Bind(host, type, bound, invocation, receiverSyntax, receiver);
    }

    internal static BoundExpression Bind(ConstructorServices host, NamedTypeSymbol type, BoundArgument[] arguments,
        SyntaxNode call, SyntaxNode receiverSyntax, BoundExpression? receiver)
    {
        if (type.TypeKind == TypeKind.Error)
            return new BoundErrorExpression(type, null, BoundExpressionReason.OtherError);

        // Box<T> inside Box<T> is explicit even when T is the declaration's own parameter.
        var explicitTypes = call is InvocationExpressionSyntax
        {
            Expression: GenericNameSyntax or MemberAccessExpressionSyntax { Name: GenericNameSyntax }
        };
        var open = !explicitTypes && ConstructorInference.IsOpen(type);
        if (type.IsGenericType && !open && !host.ValidateConstraints(type, receiverSyntax.GetLocation()))
            return new BoundErrorExpression(type, null, BoundExpressionReason.TypeMismatch);

        var scope = host.Scope;
        var diagnostics = scope.Diagnostics;
        if (type.IsStatic)
        {
            diagnostics.ReportStaticTypeCannotBeInstantiated(type.Name, call.GetLocation());
            return new BoundErrorExpression(type, null, BoundExpressionReason.OtherError);
        }
        if (type.IsAbstract)
        {
            diagnostics.ReportCannotInstantiateAbstractType(type.Name, call.GetLocation());
            return new BoundErrorExpression(type, null, BoundExpressionReason.OtherError);
        }

        // Close before resolution so a placeholder cannot capture the caller's type parameter.
        if (open)
        {
            var inferred = ConstructorInference.FromArguments(host, type, arguments) ??
                ConstructorInference.FromTarget(type, host.Target(call));
            if (inferred is not null && !SymbolEqualityComparer.Default.Equals(inferred, type))
                return Rebind(host, inferred, arguments, call, receiverSyntax, receiver);
            diagnostics.ReportTypeRequiresTypeArguments(type.Name, type.Arity, receiverSyntax.GetLocation());
            return new BoundErrorExpression(type, null, BoundExpressionReason.OtherError);
        }

        var constructors = type.Constructors;
        var candidates = ConstructorCandidateLookup.ForBinding(host, constructors);
        var resolution = OverloadResolver.ResolveOverload(candidates, arguments, scope.Compilation, binder: scope,
            canBindLambda: host.Compatible, callSyntax: call);
        if (resolution.IsAmbiguous)
        {
            diagnostics.ReportCallIsAmbiguous(type.Name, resolution.AmbiguousCandidates, call.GetLocation());
            return new BoundErrorExpression(type, null, BoundExpressionReason.Ambiguous,
                ImmutableArray<Symbol>.CastUp(resolution.AmbiguousCandidates));
        }

        if (resolution.Method is { } constructor)
        {
            if (!host.Accessible(constructor, receiverSyntax.GetLocation()))
                return new BoundErrorExpression(type, null, BoundExpressionReason.Inaccessible);
            host.ReportUse(constructor, call.GetLocation());
            var converted = host.Convert(constructor, arguments, call);
            var initializer = call is InvocationExpressionSyntax { Initializer: { } syntax }
                ? host.Initialize(type, syntax) : null;
            if (!constructor.SetsRequiredMembers)
                CheckRequired(diagnostics, type, call, initializer);
            return new BoundObjectCreationExpression(constructor, converted, receiver, initializer);
        }

        // A hidden constructor can explain a failure but cannot win the call.
        if (candidates.Length != constructors.Length)
        {
            var fallback = OverloadResolver.ResolveOverload(constructors, arguments, scope.Compilation, binder: scope,
                canBindLambda: host.Compatible, callSyntax: call);
            if (!fallback.IsAmbiguous && fallback.Method is { } hidden && !host.Accessible(hidden, receiverSyntax.GetLocation()))
                return new BoundErrorExpression(type, null, BoundExpressionReason.Inaccessible);
        }

        if (!explicitTypes && ConstructorInference.FromArguments(host, type, arguments) is { } alternative &&
            !SymbolEqualityComparer.Default.Equals(alternative, type))
            return Rebind(host, alternative, arguments, call, receiverSyntax, receiver);

        host.ReportSuppressed(arguments);
        diagnostics.ReportNoOverloadForMethod("constructor for type", type.Name, arguments.Length, call.GetLocation());
        return new BoundErrorExpression(type, null, BoundExpressionReason.OverloadResolutionFailed);
    }

    private static BoundExpression Rebind(ConstructorServices host, NamedTypeSymbol type, BoundArgument[] arguments,
        SyntaxNode call, SyntaxNode receiverSyntax, BoundExpression? receiver)
    {
        if (call is InvocationExpressionSyntax invocation)
        {
            host.ClearLambdas(invocation);
            return Bind(host, type, invocation, receiverSyntax, receiver);
        }
        return Bind(host, type, arguments, call, receiverSyntax, receiver);
    }

    private static void CheckRequired(DiagnosticBag diagnostics, NamedTypeSymbol type, SyntaxNode call, BoundObjectInitializer? initializer)
    {
        // Only direct assignments belong to this object. Nested creations validate themselves.
        HashSet<string>? assigned = null;
        for (var owner = type; owner is not null; owner = owner.BaseType)
        {
            foreach (var member in owner.GetMembers())
            {
                if (member is not (FieldSymbol { IsRequired: true } or PropertySymbol { IsRequired: true }))
                    continue;
                if (assigned is null && initializer is not null)
                {
                    assigned = new HashSet<string>(StringComparer.Ordinal);
                    foreach (var entry in initializer.Entries)
                    {
                        if (entry is BoundObjectInitializerAssignmentEntry assignment)
                            assigned.Add(assignment.Member.Name);
                    }
                }
                if (assigned is null || !assigned.Contains(member.Name))
                    diagnostics.ReportRequiredMemberMustBeSet(member.Name, call.GetLocation());
            }
        }
    }
}
