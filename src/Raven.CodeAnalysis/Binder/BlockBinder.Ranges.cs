using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : RangeExpressionServices
{
    protected override TypeSymbol GetIndexType() =>
        Compilation.GetTypeByMetadataName("System.Index") ?? Compilation.ErrorTypeSymbol;

    protected override TypeSymbol GetRangeType() =>
        Compilation.GetTypeByMetadataName("System.Range") ?? Compilation.ErrorTypeSymbol;

    TypeSymbol RangeExpressionServices.IndexType => GetIndexType();

    TypeSymbol RangeExpressionServices.RangeType => GetRangeType();

    BoundExpression RangeExpressionServices.Operand(ExpressionSyntax syntax) => BindExpression(syntax);

    BoundExpression RangeExpressionServices.ConvertOffset(BoundExpression value, ExpressionSyntax syntax)
        => ConvertRangeOperand(value, Compilation.GetSpecialType(SpecialType.System_Int32), syntax);

    private BoundExpression ConvertRangeOperand(BoundExpression value, TypeSymbol target, ExpressionSyntax syntax)
    {
        if (target.TypeKind == TypeKind.Error || !ShouldAttemptConversion(value))
            return value;

        var source = value.Type ?? Compilation.ErrorTypeSymbol;
        if (IsAssignable(target, source, out var conversion))
            return ApplyConversion(value, target, conversion, syntax);

        ReportCannotConvertFromTypeToType(
            source.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
            target.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
            syntax.GetLocation());
        return new BoundErrorExpression(target, null, BoundExpressionReason.TypeMismatch);
    }
}
