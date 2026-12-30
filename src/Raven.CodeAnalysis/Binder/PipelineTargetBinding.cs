using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class PipelineTargetBinding
{
    internal static BoundExpression Bind(PipelineServices host, ExpressionSyntax target, BoundExpression value,
        bool implicitCall, out ImmutableArray<TypeSymbol> types)
    {
        types = [];
        if (target is GenericNameSyntax generic)
        {
            if (host.TypeArguments(generic) is not { } arguments)
                return host.Factory.ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            types = arguments;
            // Keep definitions open until resolution can infer leading arguments from the source.
            var token = generic.Identifier;
            var methods = host.Scope.LookupSymbols(token.ValueText).OfType<MethodSymbol>().ToImmutableArray();
            var extensions = Extensions(host.Scope, token.ValueText, value);
            if (methods.IsEmpty && extensions.IsEmpty)
                return host.Ordinary(generic);
            return host.Group(null, Combine(methods, extensions), token.GetLocation());
        }

        if (target is IdentifierNameSyntax identifier)
        {
            var token = identifier.Identifier;
            var extensions = Extensions(host.Scope, token.ValueText, value);
            if (extensions.IsEmpty)
                return host.Ordinary(identifier);
            if (!host.Scope.LookupSymbols(token.ValueText).Any())
                return host.Group(null, extensions, token.GetLocation());

            var ordinary = host.Ordinary(identifier);
            return ordinary switch
            {
                BoundErrorExpression => host.Group(null, extensions, token.GetLocation()),
                BoundMethodGroupExpression group => host.Group(group.Receiver, Combine(group.Methods, extensions), token.GetLocation()),
                _ => ordinary
            };
        }

        if (implicitCall)
            RecordLambda(host, target, value);
        return host.Ordinary(target);
    }

    private static ImmutableArray<MethodSymbol> Extensions(Binder scope, string name, BoundExpression value)
    {
        if (!OverloadArgumentMapper.IsExtensionReceiver(value))
            return [];
        var type = value.Type.UnwrapLiteralType() ?? value.Type;
        if (type is null || type.TypeKind == TypeKind.Error)
            return [];
        var methods = scope.LookupExtensionMethods(name, type).ToImmutableArray();
        return methods.IsEmpty ? scope.LookupExtensionMethods(name, type, includePartialMatches: true).ToImmutableArray() : methods;
    }

    // The host checks accessibility and removes duplicates for the combined group.
    private static ImmutableArray<MethodSymbol> Combine(ImmutableArray<MethodSymbol> methods, ImmutableArray<MethodSymbol> extensions)
        => methods.IsEmpty ? extensions : extensions.IsEmpty ? methods : methods.AddRange(extensions);

    private static void RecordLambda(PipelineServices host, ExpressionSyntax expression, BoundExpression value)
    {
        while (expression is ParenthesizedExpressionSyntax parenthesized)
            expression = parenthesized.Expression;
        if (expression is not FunctionExpressionSyntax lambda)
            return;
        var first = lambda switch
        {
            SimpleFunctionExpressionSyntax simple => simple.Parameter,
            ParenthesizedFunctionExpressionSyntax { ParameterList.Parameters.Count: > 0 } list => list.ParameterList.Parameters[0],
            _ => null
        };
        if (first is null || first.TypeAnnotation?.Type is not null)
            return;
        var type = value.Type.UnwrapLiteralType() ?? value.Type;
        if (type is null || type.TypeKind == TypeKind.Error)
            return;
        var compilation = host.Scope.Compilation;
        var unit = compilation.GetSpecialType(SpecialType.System_Unit);
        if (compilation.CreateFunctionTypeSymbol([type], unit) is NamedTypeSymbol candidate)
            host.Remember(lambda, candidate);
    }
}
