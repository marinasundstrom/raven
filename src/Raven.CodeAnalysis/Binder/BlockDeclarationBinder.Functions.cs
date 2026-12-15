using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected readonly Dictionary<string, List<MethodSymbol>> _functions = new();

    protected abstract MethodSymbol? ResolveLocalFunction(FunctionStatementSyntax function);

    protected void AddFunctionToScope(MethodSymbol symbol)
    {
        if (!_functions.TryGetValue(symbol.Name, out var functions))
        {
            functions = new List<MethodSymbol>();
            _functions.Add(symbol.Name, functions);
        }

        functions.Add(symbol);
    }

    private void DeclareBlockFunction(BlockScope scope, FunctionStatementSyntax function)
    {
        if (ResolveLocalFunction(function) is not { } symbol)
            return;

        var name = symbol.Name;
        var counts = scope.FunctionCounts ??= new();
        _functions.TryGetValue(name, out var overloads);
        if (!counts.TryGetValue(name, out var start))
            counts.Add(name, overloads?.Count ?? 0);
        else if (overloads is not null)
        {
            for (var i = start; i < overloads.Count; i++)
            {
                if (HaveSameSignature(overloads[i], symbol))
                {
                    _diagnostics.ReportFunctionAlreadyDefined(name, function.Identifier.GetLocation());
                    return;
                }
            }
        }

        AddFunctionToScope(symbol);
    }

    protected static bool HaveSameSignature(MethodSymbol first, MethodSymbol second)
    {
        var left = first.Parameters;
        var right = second.Parameters;
        if (left.Length != right.Length)
            return false;

        if (first.TypeParameters.Length != second.TypeParameters.Length)
            return false;

        for (int i = 0; i < left.Length; i++)
        {
            var firstType = left[i].Type;
            var secondType = right[i].Type;

            if (!AreTypesEquivalent(firstType, secondType, first, second))
                return false;
        }

        return true;

        static bool AreTypesEquivalent(TypeSymbol firstType, TypeSymbol secondType, MethodSymbol firstMethod, MethodSymbol secondMethod)
        {
            if (SymbolEqualityComparer.Default.Equals(firstType, secondType))
                return true;

            if (firstType is TypeParameterSymbol firstParam && secondType is TypeParameterSymbol secondParam)
            {
                if (!SymbolEqualityComparer.Default.Equals(firstParam.ContainingSymbol, firstMethod) ||
                    !SymbolEqualityComparer.Default.Equals(secondParam.ContainingSymbol, secondMethod))
                {
                    return false;
                }

                if (firstParam is SourceTypeParameterSymbol firstSource && secondParam is SourceTypeParameterSymbol secondSource)
                    return firstSource.Ordinal == secondSource.Ordinal;

                return SymbolEqualityComparer.Default.Equals(firstParam, secondParam);
            }

            if (firstType is NamedTypeSymbol firstNamed && secondType is NamedTypeSymbol secondNamed)
            {
                if (!SymbolEqualityComparer.Default.Equals(firstNamed.ConstructedFrom, secondNamed.ConstructedFrom))
                    return false;

                var firstArguments = firstNamed.TypeArguments;
                var secondArguments = secondNamed.TypeArguments;

                if (firstArguments.Length != secondArguments.Length)
                    return false;

                for (int i = 0; i < firstArguments.Length; i++)
                {
                    if (!AreTypesEquivalent(firstArguments[i], secondArguments[i], firstMethod, secondMethod))
                        return false;
                }

                return true;
            }

            if (firstType is ArrayTypeSymbol firstArray && secondType is ArrayTypeSymbol secondArray)
            {
                if (firstArray.Rank != secondArray.Rank)
                    return false;

                return AreTypesEquivalent(firstArray.ElementType, secondArray.ElementType, firstMethod, secondMethod);
            }

            return false;
        }
    }
}
