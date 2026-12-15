using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal abstract partial class Binder
{
    protected void ReportCannotConvertFromTypeToType(object? fromType, object? toType, Location location)
    {
        if (fromType is TypeSymbol source && toType is TypeSymbol target)
        {
            ReportTypeMismatch(source, target, location, assignment: false);
            return;
        }

        // Some callers already supply display text or another diagnostic argument.
        var format = SymbolDisplayFormat.MinimallyQualifiedFormat;
        _diagnostics.ReportCannotConvertFromTypeToType(
            fromType is TypeSymbol from ? from.ToDisplayStringForDiagnostics(format) : fromType,
            toType is TypeSymbol to ? to.ToDisplayStringForDiagnostics(format) : toType, location);
    }

    protected void ReportCannotAssignFromTypeToType(TypeSymbol fromType, TypeSymbol toType, Location location)
        => ReportTypeMismatch(fromType, toType, location, assignment: true);

    private void ReportTypeMismatch(TypeSymbol source, TypeSymbol target, Location location, bool assignment)
    {
        var format = SymbolDisplayFormat.MinimallyQualifiedFormat;
        var toDisplay = target.ToDisplayStringForDiagnostics(format);
        if (assignment && source.TypeKind == TypeKind.Null)
        {
            _diagnostics.ReportCannotAssignNullToType(toDisplay, location);
            return;
        }

        var fromDisplay = source.ToDisplayStringForDiagnostics(format);
        if (source is ArrayTypeSymbol fromArray && target is ArrayTypeSymbol { FixedLength: int toLength })
        {
            if (fromArray.FixedLength is not int fromLength)
            {
                _diagnostics.ReportCannotConvertOpenArrayToFixedSizeArray(fromDisplay, toDisplay, location);
                return;
            }
            if (fromLength != toLength)
            {
                _diagnostics.ReportCannotConvertFixedSizeArrayToDifferentSize(fromDisplay, toDisplay, fromLength, toLength, location);
                return;
            }
        }

        if (assignment)
            _diagnostics.ReportCannotAssignFromTypeToType(fromDisplay, toDisplay, location);
        else
            _diagnostics.ReportCannotConvertFromTypeToType(fromDisplay, toDisplay, location);

        if (source.ContainsErrorType() || target.ContainsErrorType())
            return;

        var conversion = BindingRuntime.ClassifyConversion(source, target, true);
        if (conversion.Exists && !conversion.IsImplicit)
            _diagnostics.ReportExplicitConversionExists(fromDisplay, toDisplay, location);
    }

    protected void ReportCannotAssignExpressionToType(BoundExpression expression, TypeSymbol toType, Location location)
    {
        if (IsNullValueExpression(expression) && !toType.IsNullable)
        {
            var toArg = toType.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat);
            _diagnostics.ReportCannotAssignNullToType(toArg, location);
            return;
        }

        ReportCannotAssignFromTypeToType(expression.Type!, toType, location);
    }

    protected void ReportCannotConvertExpressionToType(BoundExpression expression, TypeSymbol toType, Location location)
    {
        if (IsNullValueExpression(expression) && !toType.IsNullable)
        {
            var toArg = toType.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat);
            _diagnostics.ReportCannotAssignNullToType(toArg, location);
            return;
        }

        ReportCannotConvertFromTypeToType(
            expression.Type!.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            toType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            location);
    }

    private static bool IsNullValueExpression(BoundExpression expression)
        => expression switch
        {
            BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral } => true,
            BoundDefaultValueExpression { Type.IsNullable: true } => true,
            BoundParenthesizedExpression parenthesized => IsNullValueExpression(parenthesized.Expression),
            _ => false,
        };
}
