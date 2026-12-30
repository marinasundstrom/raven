using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract TypeSymbol GetIndexType();
    protected abstract TypeSymbol GetRangeType();
    protected abstract bool TryInferBestCommonType(TypeSymbol left, TypeSymbol right, out TypeSymbol bestCommonType);

    private (BoundExpression Collection, ForIterationInfo Iteration) BindForRangeIteration(
        ForStatementSyntax statement, RangeExpressionSyntax syntax)
    {
        var (collection, element) = BindIterationRange(syntax);
        if (collection is not BoundRangeExpression range)
            return (collection, ForIterationInfo.ForNonGeneric(element));

        var step = BindRangeStep(statement, element);
        if (step is null)
        {
            var error = InvalidRange();
            return (error.Collection, ForIterationInfo.ForNonGeneric(error.Element));
        }

        return (range, ForIterationInfo.ForRange(element, range.Left!.Value, range.Right!.Value, step, range, range.IsUpperExclusive));
    }

    private BoundExpression? BindRangeStep(ForStatementSyntax statement, TypeSymbol element)
    {
        if (statement.ByKeyword.Kind != SyntaxKind.ByKeyword)
            return RangeLiteral(element, 1);

        if (statement.StepExpression is not { } syntax)
        {
            _diagnostics.ReportRangeForLoopStepCannotBeZero(statement.ByKeyword.GetLocation());
            return null;
        }

        var value = BindExpression(syntax);
        if (value is BoundErrorExpression)
            return null;
        var step = ConvertBoundary(value, element, syntax);
        if (step is null)
            return null;

        var constant = step is BoundLiteralExpression literal ? literal.Value :
            TryEvaluateInitializer(step, syntax, out var result) ? result : null;
        if (!IsZeroStep(constant))
            return step;

        _diagnostics.ReportRangeForLoopStepCannotBeZero(syntax.GetLocation());
        return null;
    }

    // Loops, comprehensions and range spreads share the same endpoint semantics.
    protected (BoundExpression Collection, TypeSymbol Element) BindIterationRange(RangeExpressionSyntax syntax)
    {
        var left = syntax.LeftExpression;
        var right = syntax.RightExpression;
        var start = BindRangeBoundary(left);
        if (start is BoundErrorExpression)
            return InvalidRange();
        var end = BindRangeBoundary(right);
        if (end is BoundErrorExpression)
            return InvalidRange();
        if (end is null)
        {
            _diagnostics.ReportRangeForLoopRequiresEnd(syntax.GetLocation());
            return InvalidRange();
        }

        var endType = TypeSymbolNormalization.NormalizeForInference(end.Type ?? ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol);
        var startType = start?.Type is { } type ? TypeSymbolNormalization.NormalizeForInference(type) : endType;
        if (!TryInferBestCommonType(startType, endType, out var inferred))
        {
            ReportRangeMismatch(startType, endType, syntax);
            return InvalidRange();
        }

        var element = inferred.UnwrapLiteralType() ?? inferred;
        if (!SupportsRange(element.SpecialType))
        {
            ReportRangeMismatch(element, ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Int32), syntax);
            return InvalidRange();
        }

        var first = start is null ? RangeLiteral(element, 0) : ConvertBoundary(start, element, left!);
        if (first is null)
            return InvalidRange();
        var last = ConvertBoundary(end, element, right!);
        if (last is null)
            return InvalidRange();

        var index = GetIndexType();
        return (new BoundRangeExpression(new BoundIndexExpression(first, false, index),
            new BoundIndexExpression(last, false, index), GetRangeType(), syntax.EqualsToken.Kind != SyntaxKind.EqualsToken), element);
    }

    private (BoundExpression Collection, TypeSymbol Element) InvalidRange()
    {
        var error = ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol;
        return (new BoundErrorExpression(error, null, BoundExpressionReason.TypeMismatch), error);
    }

    private BoundExpression? BindRangeBoundary(ExpressionSyntax? syntax)
    {
        if (syntax is null || syntax.IsMissing)
            return null;
        var value = BindExpression(syntax);
        if (value is not BoundIndexExpression index)
            return value;
        if (!index.IsFromEnd)
            return index.Value;
        _diagnostics.ReportRangeForLoopFromEndNotSupported(syntax.GetLocation());
        return InvalidRange().Collection;
    }

    private BoundExpression? ConvertBoundary(BoundExpression value, TypeSymbol target, ExpressionSyntax syntax)
    {
        if (!ShouldAttemptConversion(value))
            return value;
        if (!TryConvertValue(value, target, syntax, out var converted))
        {
            ReportRangeMismatch(value.Type ?? ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol, target, syntax);
            return null;
        }
        return converted is BoundErrorExpression ? null : converted;
    }

    private void ReportRangeMismatch(TypeSymbol source, TypeSymbol target, ExpressionSyntax syntax)
        => _diagnostics.ReportCannotConvertFromTypeToType(
            source.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
            target.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());

    protected ForIterationInfo ClassifyRangeIteration(BoundRangeExpression range, ExpressionSyntax syntax)
    {
        var services = (TypeSyntaxLookupServices)BindingRuntime;
        if (range.Right is not { } end)
        {
            _diagnostics.ReportRangeForLoopRequiresEnd(syntax.GetLocation());
            return ForIterationInfo.ForNonGeneric(services.ErrorTypeSymbol);
        }
        if (range.Left?.IsFromEnd == true || end.IsFromEnd)
        {
            _diagnostics.ReportRangeForLoopFromEndNotSupported(syntax.GetLocation());
            return ForIterationInfo.ForNonGeneric(services.ErrorTypeSymbol);
        }

        var element = services.GetSpecialType(SpecialType.System_Int32);
        var start = range.Left ?? new BoundIndexExpression(RangeLiteral(element, 0), false, GetIndexType());
        var normalized = range.Left is null ? new BoundRangeExpression(start, end, range.Type, range.IsUpperExclusive) : range;
        return ForIterationInfo.ForRange(element, start.Value, end.Value, RangeLiteral(element, 1), normalized, range.IsUpperExclusive);
    }

    private static bool SupportsRange(SpecialType type) => type is
        SpecialType.System_Byte or SpecialType.System_SByte or SpecialType.System_Int16 or SpecialType.System_UInt16 or
        SpecialType.System_Int32 or SpecialType.System_UInt32 or SpecialType.System_Int64 or SpecialType.System_UInt64 or
        SpecialType.System_Char or SpecialType.System_Single or SpecialType.System_Double or SpecialType.System_Decimal;

    private static BoundLiteralExpression RangeLiteral(TypeSymbol type, int number)
    {
        object value = type.SpecialType switch
        {
            SpecialType.System_Byte => (byte)number,
            SpecialType.System_SByte => (sbyte)number,
            SpecialType.System_Int16 => (short)number,
            SpecialType.System_UInt16 => (ushort)number,
            SpecialType.System_UInt32 => (uint)number,
            SpecialType.System_Int64 => (long)number,
            SpecialType.System_UInt64 => (ulong)number,
            SpecialType.System_Char => (char)number,
            SpecialType.System_Single => (float)number,
            SpecialType.System_Double => (double)number,
            SpecialType.System_Decimal => (decimal)number,
            _ => number
        };
        var kind = type.SpecialType == SpecialType.System_Char
            ? BoundLiteralExpressionKind.CharLiteral : BoundLiteralExpressionKind.NumericLiteral;
        return new BoundLiteralExpression(kind, value, type);
    }

    private static bool IsZeroStep(object? value) => value is
        (byte)0 or (sbyte)0 or (short)0 or (ushort)0 or 0 or 0u or 0L or 0UL or (char)0 or 0f or 0d or 0m;
}
