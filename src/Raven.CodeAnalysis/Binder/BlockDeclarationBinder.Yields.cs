using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract AttributeValidationServices AttributeServices { get; }
    protected abstract ForIterationInfo ClassifyForIteration(BoundExpression collection, ExpressionSyntax iterationSyntax);
    protected abstract bool TryClassifyAwaitForEnumerator(TypeSymbol collectionType, out ForIterationInfo iteration);

    protected BoundStatement BindYieldStatement(YieldStatementSyntax syntax)
    {
        if (syntax.Expression is BreakExpressionSyntax)
        {
            ResolveIteratorInfoForCurrentMethod();
            return new BoundReturnStatement(null);
        }

        var operand = RecoverYieldOperand(syntax.Expression);
        if (_expressionContextDepth > 0)
            return new BoundExpressionStatement(BindExpression(operand));

        var value = BindYieldValue(operand, syntax.FromKeyword.Kind != SyntaxKind.None);
        return new BoundYieldStatement(value.Expression, value.ElementType, value.Kind, value.Iteration);
    }

    protected BoundExpression BindYieldExpression(YieldExpressionSyntax syntax)
    {
        if (syntax.Expression is BreakExpressionSyntax)
        {
            ResolveIteratorInfoForCurrentMethod();
            return new BoundReturnExpression(null, GetAbruptExpressionType(syntax));
        }

        var value = BindYieldValue(RecoverYieldOperand(syntax.Expression), syntax.FromKeyword.Kind != SyntaxKind.None);
        var unit = ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Unit);
        return new BoundYieldExpression(value.Expression, value.ElementType, value.Kind, unit, value.Iteration);
    }

    private static ExpressionSyntax RecoverYieldOperand(ExpressionSyntax operand)
        => operand is ReturnExpressionSyntax { Expression: { } recovered } ? recovered : operand;

    private (BoundExpression Expression, TypeSymbol ElementType, IteratorMethodKind Kind, ForIterationInfo? Iteration)
        BindYieldValue(ExpressionSyntax operand, bool delegating)
    {
        var (kind, element) = ResolveIteratorInfoForCurrentMethod();
        if (element.TypeKind == TypeKind.Error)
            element = AsyncReturns.ErrorTypeSymbol;

        if (delegating)
        {
            var collection = BindExpression(operand);
            return (collection, element, kind, BindYieldFromIteration(collection, operand, kind, element));
        }

        var expression = element.TypeKind == TypeKind.Error
            ? BindExpression(operand)
            : BindExpressionWithTargetType(operand, element);
        if (element.TypeKind != TypeKind.Error && ShouldAttemptConversion(expression))
        {
            if (!TryConvertValue(expression, element, operand, out var converted))
            {
                var location = operand.GetLocation();
                ReportInvalidConversion(converted, element, location);
                if (converted.Type is { } source)
                    ReportYieldConversionHint(source, element, location, BindingRuntime.ClassifyConversion(source, element, true));
            }
            expression = converted;
        }
        return (expression, element, kind, null);
    }

    private ForIterationInfo BindYieldFromIteration(BoundExpression collection, ExpressionSyntax syntax,
        IteratorMethodKind kind, TypeSymbol element)
    {
        var iteration = kind is IteratorMethodKind.AsyncEnumerable or IteratorMethodKind.AsyncEnumerator &&
            collection.Type is { } collectionType && TryClassifyAwaitForEnumerator(collectionType, out var asyncIteration)
            ? asyncIteration
            : ClassifyForIteration(collection, syntax);

        // Delegation converts each source element, never the collection or a constant value.
        var source = iteration.ElementType;
        if (!source.ContainsErrorType() && !element.ContainsErrorType())
        {
            var conversion = BindingRuntime.ClassifyConversion(source, element, true);
            if (!conversion.Exists || !conversion.IsImplicit)
            {
                var location = syntax.GetLocation();
                _diagnostics.ReportCannotConvertFromTypeToType(
                    source.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    element.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), location);
                ReportYieldConversionHint(source, element, location, conversion);
            }
        }

        if (iteration.Kind == ForIterationKind.Async && _containingSymbol is MethodSymbol method &&
            AsyncIteratorCancellationUtilities.GetEffectiveEnumeratorCancellationParameter(AttributeServices, method, kind) is { } token)
            return iteration with { CancellationToken = new BoundParameterAccess(token) };
        return iteration;
    }

    private void ReportYieldConversionHint(TypeSymbol source, TypeSymbol element, Location location, Conversion conversion)
    {
        if (conversion.IsExplicit)
            _diagnostics.ReportExplicitConversionExists(
                source.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat),
                element.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat), location);
    }
}
