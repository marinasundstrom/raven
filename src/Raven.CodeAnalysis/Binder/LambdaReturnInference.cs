using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class LambdaReturnInference
{
    internal static TypeSymbol? Prepare(AsyncReturnTypeServices returns, DiagnosticBag diagnostics,
        FunctionExpressionBinder binder, SourceLambdaSymbol symbol, TypeSyntax? annotation, TypeSymbol? expected,
        ImmutableArray<NamedTypeSymbol> candidates, out TypeSymbol? declared, out bool invalid)
    {
        declared = annotation is null ? null : binder.BindTypeSyntaxAndReport(annotation, refKindHint: RefKind.None);
        invalid = false;
        if (symbol.IsAsync && annotation is not null && declared is not null && !ValidAsync(returns, declared))
        {
            diagnostics.ReportAsyncReturnTypeMustBeTaskLike(
                declared.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(returns, declared), annotation.GetLocation());
            declared = returns.GetSpecialType(SpecialType.System_Threading_Tasks_Task);
            invalid = true;
            symbol.MarkAsyncReturnTypeError();
        }

        if (annotation is null)
        {
            if (symbol.IsAsync)
                symbol.SetShouldDeferAsyncReturnDiagnostics(expected is null || candidates.Length > 1 ||
                    LambdaBodyReplay.ContainsTypeParameter(expected));
            else if (expected is not null && (LambdaBodyReplay.ContainsTypeParameter(expected, binder) ||
                (IsCompletion(expected) && HasValueCandidate(candidates))))
                expected = null;
        }
        symbol.SetReturnType(declared ?? expected ?? returns.ErrorTypeSymbol);
        return expected;
    }

    private static bool IsCompletion(TypeSymbol type) =>
        type.SpecialType is SpecialType.System_Unit or SpecialType.System_Void;

    private static bool HasValueCandidate(ImmutableArray<NamedTypeSymbol> candidates)
    {
        foreach (var candidate in candidates)
            if (candidate.GetDelegateInvokeMethod()?.ReturnType is { } result && !IsCompletion(result))
                return true;
        return false;
    }

    private static bool ValidAsync(AsyncReturnTypeServices returns, TypeSymbol type) =>
        AsyncReturnTypeUtilities.IsValidAsyncReturnType(type) ||
        AsyncReturnTypeUtilities.TryGetRuntimeIterator(returns, type, out _, out _);

    internal static TypeSymbol Select(AsyncReturnTypeServices returns, FunctionExpressionServices conversions,
        SourceLambdaSymbol symbol, BoundExpression body, TypeSymbol? declared, TypeSymbol? iteratorReturn, bool yields,
        NamedTypeSymbol? primary, ImmutableArray<NamedTypeSymbol> candidates, out NamedTypeSymbol? selected, out TypeSymbol? inferred)
    {
        var collected = ReturnTypeCollector.Infer(body);
        var unit = returns.GetSpecialType(SpecialType.System_Unit);
        inferred = body.Type;
        if (declared is null && inferred is { TypeKind: not TypeKind.Error })
            inferred = TypeSymbolNormalization.NormalizeForInference(inferred);
        if (collected is not null && (inferred is null || SymbolEqualityComparer.Default.Equals(inferred, unit)))
            inferred = collected;

        var asyncReturn = symbol.IsAsync ? AsyncReturnTypeUtilities.InferAsyncReturnType(returns, collected) : null;
        var payload = asyncReturn is null ? null : AsyncReturnTypeUtilities.ExtractAsyncResultType(returns, asyncReturn);
        var result = yields ? iteratorReturn ?? inferred : payload ?? inferred;
        selected = Choose(returns, conversions, candidates, primary, result, symbol.IsAsync, yields);
        var target = selected?.GetDelegateInvokeMethod()?.ReturnType;
        if (target?.TypeKind == TypeKind.Error)
            target = null;

        if (declared is { TypeKind: not TypeKind.Error })
            return declared;
        if (iteratorReturn is { TypeKind: not TypeKind.Error })
            return iteratorReturn;
        if (symbol.IsIterator && target is not null && IteratorAnalysis.Kind(target) != IteratorMethodKind.None)
            return target;

        var open = target is not null && LambdaBodyReplay.ContainsTypeParameter(target);
        if (!symbol.IsAsync)
            return target is not null && !open ? target : inferred ?? target ?? returns.ErrorTypeSymbol;

        // A concrete target owns the builder. An open Task<T> learns T from the body.
        if (target is not null && !open && (target.SpecialType == SpecialType.System_Void
            ? SymbolEqualityComparer.Default.Equals(payload, unit) : ValidAsync(returns, target)))
            return target;
        if (asyncReturn is { TypeKind: not TypeKind.Error })
            return asyncReturn;
        return open ? AsyncReturnTypeUtilities.InferAsyncReturnType(returns, collected ?? inferred ?? target) : returns.ErrorTypeSymbol;
    }

    private static NamedTypeSymbol? Choose(AsyncReturnTypeServices returns, FunctionExpressionServices conversions,
        ImmutableArray<NamedTypeSymbol> candidates, NamedTypeSymbol? primary, TypeSymbol? result, bool async, bool yields)
    {
        var taskBody = async && !yields;
        if (candidates.IsDefaultOrEmpty || (!taskBody && primary is null))
            return primary;

        NamedTypeSymbol? fallbackTask = null;
        NamedTypeSymbol? match = null;
        NamedTypeSymbol? sync = null;
        foreach (var candidate in candidates)
        {
            if (candidate.GetDelegateInvokeMethod()?.ReturnType is not { } target || target.TypeKind == TypeKind.Error)
                continue;
            var compatible = async && (yields ? IteratorAnalysis.Kind(target) != IteratorMethodKind.None : ValidAsync(returns, target));
            if (async && !compatible && target.SpecialType != SpecialType.System_Void)
                continue;
            var expected = taskBody ? AsyncReturnTypeUtilities.ExtractAsyncResultType(returns, target) ?? target : target;
            if (taskBody && target.GetNonNullableType() is NamedTypeSymbol { OriginalDefinition.SpecialType: SpecialType.System_Threading_Tasks_Task_T })
                fallbackTask ??= candidate;
            if (result is null || result.TypeKind == TypeKind.Error || expected.TypeKind == TypeKind.Error)
                continue;

            // An unfixed result remains eligible. A concrete identity match wins over
            // earlier task candidates whose payload needs conversion or cannot bind.
            if (expected is not TypeParameterSymbol)
            {
                var conversion = conversions.ClassifyConversion(result, expected, includeUserDefined: true);
                if (!conversion.Exists || !conversion.IsImplicit)
                    continue;
                if (taskBody && conversion.IsIdentity)
                    return candidate;
            }
            if (!async)
                return candidate;
            if (compatible)
                match ??= candidate;
            else
                sync ??= candidate;
        }
        return match ?? fallbackTask ?? sync ?? primary;
    }
}
