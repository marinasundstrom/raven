using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class InvocationTargetHints
{
    internal static int Index(MethodSymbol method, ArgumentSyntax argument, int index, BoundExpression? receiver, TypeSymbol? pipe)
    {
        var parameters = method.Parameters;
        if (argument.NameColon is { } named)
        {
            var name = named.Name.Identifier.ValueText;
            for (var i = 0; i < parameters.Length; i++)
            {
                if (string.Equals(parameters[i].Name, name, StringComparison.OrdinalIgnoreCase))
                    return i;
            }
            return -1;
        }

        if (pipe is not null || (method.IsExtensionMethod && receiver is not null))
            index++;
        if (index < parameters.Length)
            return index;
        return parameters.Length > 0 && parameters[^1].IsVarParams ? parameters.Length - 1 : -1;
    }

    internal static TypeSymbol Target(MethodSymbol method, int index, ArgumentSyntax argument, int count,
        BoundExpression? receiver, TypeSymbol? pipe)
    {
        var type = InvocationTypeInference.ParameterType(method, index, receiver, pipe);
        if (!method.Parameters[index].IsVarParams || argument.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken)
            return type;

        // A single lambda needs an element context even when a whole collection would fit here.
        var offset = pipe is not null || (method.IsExtensionMethod && receiver is not null) ? 1 : 0;
        if (argument.Expression is FunctionExpressionSyntax ||
            (argument.NameColon is null && count + offset > method.Parameters.Length))
            return ParamsArgumentBinding.ElementType(type) ?? type;
        return type;
    }

    internal static TypeSymbol? Common(ImmutableArray<MethodSymbol> methods, ArgumentSyntax argument, int index,
        int count, BoundExpression? receiver, TypeSymbol? pipe, out RefKind kind)
    {
        kind = RefKind.None;
        TypeSymbol? common = null;
        var first = true;
        foreach (var method in methods)
        {
            if (method is null)
                continue;
            var position = Index(method, argument, index, receiver, pipe);
            if (position < 0)
            {
                kind = RefKind.None;
                return null;
            }

            var current = method.Parameters[position].RefKind;
            if (first)
            {
                kind = current;
                common = Target(method, position, argument, count, receiver, pipe);
                first = false;
                continue;
            }

            // Type and passing mode can agree independently.
            if (kind != current)
                kind = RefKind.None;
            if (common is not null && !SymbolEqualityComparer.Default.Equals(common, Target(method, position, argument, count, receiver, pipe)))
                common = null;
            if (common is null && kind == RefKind.None)
                break;
        }
        return common;
    }

    internal static TypeSymbol? Callback(ImmutableArray<MethodSymbol> methods, ArgumentSyntax argument, int index,
        int count, BoundExpression? receiver, TypeSymbol? pipe)
    {
        TypeSymbol? first = null;
        TypeSymbol? diagnostic = null;
        var arity = argument.Expression switch
        {
            ParenthesizedFunctionExpressionSyntax lambda => lambda.ParameterList.Parameters.Count,
            SimpleFunctionExpressionSyntax { Parameter.Identifier.IsMissing: false } => 1,
            _ => -1
        };
        foreach (var method in methods)
        {
            if (method is null)
                continue;
            var position = Index(method, argument, index, receiver, pipe);
            if (position < 0 || Target(method, position, argument, count, receiver, pipe) is not NamedTypeSymbol named)
                continue;
            if (named.TypeKind == TypeKind.Delegate)
            {
                diagnostic ??= named;
                if (arity < 0 || named.GetDelegateInvokeMethod()?.Parameters.Length == arity)
                    first ??= named;
            }
            else if (OverloadSpecificity.IsSystemDelegateLike(named))
            {
                // Leave the choice between a concrete delegate and System.Delegate to overload resolution.
                return null;
            }
        }
        // Keep a mismatched delegate only for the conversion diagnostic.
        return first ?? diagnostic;
    }

    internal static TypeSymbol? Resolve(TypeSymbol? hint, ExpressionSyntax expression, bool single,
        ImmutableArray<TypeParameterSymbol> parameters, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (hint is null)
            return null;
        var type = substitutions.Count == 0 ? hint : InvocationTypeInference.Substitute(hint, substitutions);
        if (parameters.IsDefaultOrEmpty || (!single && expression is not FunctionExpressionSyntax))
            return type;

        // The body can infer an open result when every input is known.
        if (expression is FunctionExpressionSyntax or IdentifierNameSyntax or MemberAccessExpressionSyntax or GenericNameSyntax &&
            type is NamedTypeSymbol { TypeKind: TypeKind.Delegate } named && named.GetDelegateInvokeMethod() is { } invoke)
        {
            foreach (var input in invoke.Parameters)
            {
                if (InvocationArgumentInference.ContainsAnyTypeParameter(input.Type, parameters))
                    return null;
            }
            return type;
        }
        return InvocationArgumentInference.ContainsAnyTypeParameter(type, parameters) ? null : type;
    }
}
