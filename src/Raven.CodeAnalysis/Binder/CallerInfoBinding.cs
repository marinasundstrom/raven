using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class CallerInfoBinding
{
    internal static BoundExpression? Create(
        CallerInfoBindingServices host,
        ParameterSymbol parameter,
        ImmutableArray<ParameterSymbol> parameters,
        BoundArgument?[] mappedArguments,
        ParameterSymbol? receiverParameter,
        SyntaxNode? receiverSyntax,
        BoundArgument[] paramsArguments,
        int paramsParameterIndex,
        SyntaxNode? callSyntax)
    {
        if (!parameter.HasExplicitDefaultValue)
            return null;

        if (CallerInfoAttributeFacts.GetEffectiveAttribute(parameter.GetAttributes(), out var kind) is not { } attribute)
            return null;

        object? value = kind switch
        {
            CallerInfoKind.LineNumber when callSyntax is SyntaxNode call => call.GetLocation().GetLineSpan().StartLinePosition.Line + 1,
            CallerInfoKind.FilePath when callSyntax is SyntaxNode call => call.SyntaxTree?.FilePath ?? string.Empty,
            CallerInfoKind.MemberName when callSyntax is SyntaxNode call => GetCallerMemberName(host, call),
            CallerInfoKind.ArgumentExpression when attribute.ConstructorArguments is [{ Value: string name }] && name != parameter.Name =>
                GetCallerArgumentText(host, name, parameters, mappedArguments, receiverParameter, receiverSyntax,
                    paramsArguments, paramsParameterIndex, callSyntax),
            _ => null
        };
        if (value is null)
            return null;

        var isLineNumber = value is int;
        var types = host.Types;
        var type = types.GetSpecialType(isLineNumber ? SpecialType.System_Int32 : SpecialType.System_String);
        var conversion = types.ClassifyConversion(type, parameter.Type, includeUserDefined: false);
        if (!conversion.Exists || !conversion.IsImplicit)
            return null;

        var literalKind = isLineNumber ? BoundLiteralExpressionKind.NumericLiteral : BoundLiteralExpressionKind.StringLiteral;
        return host.Apply(new BoundLiteralExpression(literalKind, value, type), parameter.Type, conversion);
    }

    private static string? GetCallerMemberName(CallerInfoBindingServices host, SyntaxNode callSyntax)
    {
        // Initializers and local functions may bind without the field/property
        // as their containing symbol. Use the nearest lexical member first.
        for (var ancestor = callSyntax; ancestor is not null; ancestor = ancestor.Parent)
        {
            if (ancestor is VariableDeclaratorSyntax variable &&
                variable.Parent?.Parent is FieldDeclarationSyntax)
                return variable.Identifier.ValueText;
            if (ancestor is not MemberDeclarationSyntax member)
                continue;
            var name = member switch
            {
                MethodDeclarationSyntax method => method.Identifier.ValueText,
                PropertyDeclarationSyntax property => property.Identifier.ValueText,
                EventDeclarationSyntax @event => @event.Identifier.ValueText,
                _ => null
            };
            if (name is not null)
                return name;
            break;
        }

        for (var symbol = host.Caller; symbol is not null; symbol = symbol.ContainingSymbol)
        {
            if (symbol is MethodSymbol method)
            {
                if (method.MethodKind == MethodKind.LambdaMethod ||
                    method.MethodKind == MethodKind.Function && method.ContainingSymbol is MethodSymbol)
                    continue;
                return method.AssociatedSymbol?.Name ?? method.Name;
            }
            if (symbol is PropertySymbol or FieldSymbol or EventSymbol)
                return symbol.Name;
        }
        return null;
    }

    private static string? GetCallerArgumentText(
        CallerInfoBindingServices host,
        string name,
        ImmutableArray<ParameterSymbol> parameters,
        BoundArgument?[] mappedArguments,
        ParameterSymbol? receiverParameter,
        SyntaxNode? receiverSyntax,
        BoundArgument[] paramsArguments,
        int paramsParameterIndex,
        SyntaxNode? callSyntax)
    {
        SyntaxNode? syntax = null;
        if (receiverParameter?.Name == name)
            syntax = receiverSyntax;
        else
        {
            for (var i = 0; i < parameters.Length; i++)
            {
                if (parameters[i].Name != name)
                    continue;
                syntax = mappedArguments[i]?.Syntax;
                if (syntax is null && i == paramsParameterIndex && paramsArguments.Length > 0)
                {
                    // A normal-form array keeps its expression. C# captures the
                    // invocation for a synthesized expanded params array.
                    syntax = paramsArguments.Length == 1 && !paramsArguments[0].IsSpread &&
                        paramsArguments[0].Type is not null &&
                        host.AcceptsArray(parameters[i].Type, paramsArguments[0].Expression)
                        ? paramsArguments[0].Syntax
                        : callSyntax;
                }
                break;
            }
        }

        if (syntax is ArgumentSyntax argumentSyntax)
            syntax = argumentSyntax.Expression;
        while (syntax is ParenthesizedExpressionSyntax parenthesized)
            syntax = parenthesized.Expression;
        return syntax?.ToString();
    }
}
