using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface RightOperandServices
{
    TypeSymbol ErrorType { get; }
    BoundExpression Prepare(BoundExpression right, TypeSymbol target, ExpressionSyntax syntax);
}

internal interface CompoundOperatorServices : RightOperandServices
{
    bool Checked(SyntaxNode? syntax);
    BoundExpression Binary(SyntaxKind kind, BoundExpression left, BoundExpression right, ExpressionSyntax syntax);
    Conversion Classify(TypeSymbol source, TypeSymbol target);
    BoundExpression ConvertResult(BoundExpression value, TypeSymbol target, ExpressionSyntax syntax);
}

internal static class CompoundOperatorBinding
{
    internal static BoundExpression Bind(CompoundOperatorServices host, DiagnosticBag diagnostics,
        BoundExpression left, BoundExpression right, TypeSymbol target, SyntaxKind kind, ExpressionSyntax syntax)
    {
        if (kind == SyntaxKind.QuestionQuestionToken)
        {
            if (target.IsReferenceType || target is NullableTypeSymbol)
                return host.Prepare(right, target, syntax);

            diagnostics.ReportOperatorCannotBeAppliedToOperandOfType("??=",
                target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.UnsupportedOperation);
        }

        if (target is NullableTypeSymbol or PointerTypeSymbol && host.Checked(syntax.Parent))
        {
            diagnostics.ReportCheckedExpressionOperationNotSupported("compound assignment", syntax.GetLocation());
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.UnsupportedOperation);
        }

        // An overload may accept a different right operand. Convert its result for storage.
        var operand = UsesOriginalOperand(kind, target) ? right : host.Prepare(right, target, syntax);
        if (operand is BoundErrorExpression)
            return operand;

        var result = host.Binary(kind, left, operand, syntax);
        if (result is BoundErrorExpression)
            return result;
        if (result is BoundBinaryExpression { Operator.MethodSymbol: null } &&
            target.SpecialType is SpecialType.System_SByte or SpecialType.System_Byte or
                SpecialType.System_Int16 or SpecialType.System_UInt16 or SpecialType.System_Char)
        {
            var conversion = host.Classify(result.Type!, target);
            return new BoundConversionExpression(result, target, conversion, isChecked: host.Checked(syntax.Parent));
        }
        return host.ConvertResult(result, target, syntax);
    }

    private static bool UsesOriginalOperand(SyntaxKind kind, TypeSymbol target) =>
        IsShift(kind) || target.TypeKind is TypeKind.Pointer or TypeKind.Class or TypeKind.Interface or TypeKind.TypeParameter ||
        (target.TypeKind == TypeKind.Struct && !CommonTypeBinding.IsNumeric(target.SpecialType) &&
            target.SpecialType is not (SpecialType.System_Char or SpecialType.System_Boolean or
                SpecialType.System_IntPtr or SpecialType.System_UIntPtr));

    internal static bool IsShift(SyntaxKind kind) => kind is
        SyntaxKind.LessThanLessThanToken or SyntaxKind.GreaterThanGreaterThanToken or SyntaxKind.GreaterThanGreaterThanGreaterThanToken;

    internal static SyntaxKind? BinaryKind(SyntaxKind assignmentOperatorKind)
    {
        return assignmentOperatorKind switch
        {
            SyntaxKind.PlusEqualsToken => SyntaxKind.PlusToken,
            SyntaxKind.MinusEqualsToken => SyntaxKind.MinusToken,
            SyntaxKind.StarEqualsToken => SyntaxKind.StarToken,
            SyntaxKind.SlashEqualsToken => SyntaxKind.SlashToken,
            SyntaxKind.PercentEqualsToken => SyntaxKind.PercentToken,
            SyntaxKind.LessThanLessThanEqualsToken => SyntaxKind.LessThanLessThanToken,
            SyntaxKind.GreaterThanGreaterThanEqualsToken => SyntaxKind.GreaterThanGreaterThanToken,
            SyntaxKind.GreaterThanGreaterThanGreaterThanEqualsToken => SyntaxKind.GreaterThanGreaterThanGreaterThanToken,
            SyntaxKind.AmpersandEqualsToken => SyntaxKind.AmpersandToken,
            SyntaxKind.BarEqualsToken => SyntaxKind.BarToken,
            SyntaxKind.CaretEqualsToken => SyntaxKind.CaretToken,
            SyntaxKind.QuestionQuestionEqualsToken => SyntaxKind.QuestionQuestionToken,
            _ => null
        };
    }
}
