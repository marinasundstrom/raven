using System;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryGetAvailableVisibleLocalType(
        IdentifierNameSyntax identifier,
        [NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;

        var name = identifier.Identifier.ValueText;
        if (string.IsNullOrEmpty(name))
            return false;

        var position = identifier.Span.Start;
        foreach (var scopeNode in EnumerateVisibleValueScopes(identifier))
        {
            var symbols = GetVisibleValueDeclarations(scopeNode);

            for (var i = 0; i < symbols.Length; i++)
            {
                var candidate = symbols[i];
                if (!string.Equals(candidate.Name, name, StringComparison.Ordinal) ||
                    candidate.Start > position ||
                    candidate.DeclarationNode is not VariableDeclaratorSyntax variableDeclarator)
                {
                    continue;
                }

                if (TryBindLocalDeclarationForStableLocalSymbol(
                        variableDeclarator,
                        out var localSymbol,
                        allowErrorType: false,
                        allowInitializerBinding: true,
                        allowBindingFallback: false,
                        allowBoundInitializerBindingWithoutFallback: true) &&
                    localSymbol.Type is { TypeKind: not TypeKind.Error } localType)
                {
                    type = localType;
                    StoreSymbolInfo(identifier, localSymbol);
                    return true;
                }

                if (variableDeclarator.Initializer is not null &&
                    TryBindLocalDeclarationForStableLocalSymbol(
                        variableDeclarator,
                        out localSymbol,
                        allowErrorType: false,
                        allowInitializerBinding: true,
                        allowBindingFallback: true) &&
                    localSymbol.Type is { TypeKind: not TypeKind.Error } reboundLocalType)
                {
                    type = reboundLocalType;
                    StoreSymbolInfo(identifier, localSymbol);
                    return true;
                }
            }
        }

        return false;
    }

    private bool TryGetEnclosingParameterTypeFromSyntax(
        IdentifierNameSyntax identifier,
        [NotNullWhen(true)] out TypeSymbol? type,
        bool allowCandidateLookup = true)
    {
        type = null;
        var name = identifier.Identifier.ValueText;

        foreach (var ancestor in identifier.Ancestors())
        {
            if (ancestor is SimpleFunctionExpressionSyntax { Parameter: { } single })
            {
                if (string.Equals(single.Identifier.ValueText, name, StringComparison.Ordinal) &&
                    TryGetAvailableParameterType(single, out type, allowCandidateLookup))
                    return true;

                continue;
            }

            var list = ancestor switch
            {
                BaseMethodDeclarationSyntax method => method.ParameterList,
                FunctionStatementSyntax function => function.ParameterList,
                MacroDeclarationSyntax macro => macro.ParameterList,
                ParenthesizedFunctionExpressionSyntax lambda => lambda.ParameterList,
                _ => null
            };
            if (list is null)
                continue;

            foreach (var parameter in list.Parameters)
            {
                if (string.Equals(parameter.Identifier.ValueText, name, StringComparison.Ordinal) &&
                    TryGetAvailableParameterType(parameter, out type, allowCandidateLookup))
                    return true;
            }
        }

        return false;
    }

    private bool TryGetAvailableParameterType(
        ParameterSyntax parameter,
        [NotNullWhen(true)] out TypeSymbol? type,
        bool allowCandidateLookup = true)
    {
        type = null;

        if (!parameter.Ancestors().OfType<FunctionExpressionSyntax>().Any() &&
            TryResolveParameterSymbolFast(parameter, out var parameterSymbol) &&
            parameterSymbol?.Type is { TypeKind: not TypeKind.Error } symbolType)
        {
            type = symbolType;
            return true;
        }

        if (TryResolveFunctionExpressionParameterSymbolFast(parameter, out var functionParameterSymbol, allowCandidateLookup) &&
            functionParameterSymbol?.Type is { TypeKind: not TypeKind.Error } functionParameterType)
        {
            type = functionParameterType;
            return true;
        }

        if (parameter.TypeAnnotation?.Type is { } typeSyntax &&
            TryGetAvailableFunctionParameterType(typeSyntax, out var syntaxType) &&
            syntaxType.TypeKind != TypeKind.Error)
        {
            type = syntaxType;
            return true;
        }

        return false;
    }
}
