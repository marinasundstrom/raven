using Raven.CodeAnalysis.Syntax;

using BoundOperator = Raven.CodeAnalysis.BinaryOperatorKind;

namespace Raven.CodeAnalysis.Operations;

internal static class OperationClassification
{
    internal static BoundNode Unwrap(BoundNode node, SyntaxNode syntax)
    {
        while (true)
        {
            switch (node)
            {
                case BoundRequiredResultExpression required:
                    node = required.Operand;
                    break;
                case BoundNullableValueExpression nullable:
                    node = nullable.Operand;
                    break;
                case BoundSpreadElement { Expression: BoundCollectionComprehensionExpression comprehension }
                    when syntax is CollectionComprehensionElementSyntax:
                    return comprehension;
                default:
                    return node;
            }
        }
    }

    internal static OperationKind Member(Symbol member) => member switch
    {
        FieldSymbol => OperationKind.FieldReference,
        PropertySymbol => OperationKind.PropertyReference,
        MethodSymbol => OperationKind.MethodReference,
        _ => OperationKind.None
    };

    internal static BinaryOperatorKind Binary(BoundOperator kind) =>
        (kind & ~(BoundOperator.Lifted | BoundOperator.Checked)) switch
        {
            BoundOperator.None => BinaryOperatorKind.None,
            BoundOperator.Addition => BinaryOperatorKind.Add,
            BoundOperator.Subtraction => BinaryOperatorKind.Subtract,
            BoundOperator.Multiplication => BinaryOperatorKind.Multiply,
            BoundOperator.Division => BinaryOperatorKind.Divide,
            BoundOperator.Equality => BinaryOperatorKind.Equals,
            BoundOperator.Inequality => BinaryOperatorKind.NotEquals,
            BoundOperator.GreaterThan => BinaryOperatorKind.GreaterThan,
            BoundOperator.LessThan => BinaryOperatorKind.LessThan,
            BoundOperator.GreaterThanOrEqual => BinaryOperatorKind.GreaterThanOrEqual,
            BoundOperator.LessThanOrEqual => BinaryOperatorKind.LessThanOrEqual,
            BoundOperator.Modulo => BinaryOperatorKind.Remainder,
            BoundOperator.BitwiseAnd => BinaryOperatorKind.And,
            BoundOperator.BitwiseOr => BinaryOperatorKind.Or,
            BoundOperator.BitwiseXor => BinaryOperatorKind.ExclusiveOr,
            BoundOperator.LogicalAnd => BinaryOperatorKind.ConditionalAnd,
            BoundOperator.LogicalOr => BinaryOperatorKind.ConditionalOr,
            BoundOperator.StringConcatenation => BinaryOperatorKind.Concatenate,
            BoundOperator.ShiftLeft => BinaryOperatorKind.LeftShift,
            BoundOperator.ShiftRight => BinaryOperatorKind.RightShift,
            BoundOperator.UnsignedShiftRight => BinaryOperatorKind.UnsignedRightShift,
            _ => BinaryOperatorKind.None
        };
}
