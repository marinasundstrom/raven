using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearBranches(LinearBodyTypes types, LinearBodyBuilder builder)
{
    // Keep the caller's lowering session by reference through each recursive branch.
    internal bool Lower<T>(ref T emitter, BoundExpression condition, int target, bool jumpIfTrue,
        SyntaxNode syntax, bool atStatementBoundary) where T : LinearBranchEmitter
    {
        while (true)
        {
            if (condition is BoundParenthesizedExpression parenthesized)
            {
                condition = parenthesized.Expression;
                continue;
            }
            if (condition is BoundUnaryExpression { Operator.OperatorKind: BoundUnaryOperatorKind.LogicalNot } negated)
            {
                condition = negated.Operand;
                jumpIfTrue = !jumpIfTrue;
                continue;
            }
            if (condition is BoundBinaryExpression { Operator.MethodSymbol: null } logical &&
                logical.Operator.OperatorKind is BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr)
            {
                var onTrue = logical.Operator.OperatorKind == BinaryOperatorKind.LogicalOr;
                if (onTrue == jumpIfTrue)
                {
                    if (!Lower(ref emitter, logical.Left, target, jumpIfTrue, syntax, atStatementBoundary))
                        return false;
                    condition = logical.Right;
                    continue;
                }
                var skipped = builder.DefineLabel();
                if (!Lower(ref emitter, logical.Left, skipped, onTrue, syntax, atStatementBoundary) ||
                    !Lower(ref emitter, logical.Right, target, jumpIfTrue, syntax, atStatementBoundary))
                    return false;
                builder.Emit(LinearInstructionKind.Label, syntax, skipped);
                return true;
            }
            break;
        }

        // Resource guards can use a null test even without general case patterns.
        if (condition is BoundIsPatternExpression guardTest && IsNotNullGuard(guardTest))
        {
            if (!emitter.BranchValue(guardTest.Expression, atStatementBoundary))
                return false;
            builder.Emit(LinearInstructionKind.ReferenceIsNull, syntax);
            jumpIfTrue = !jumpIfTrue;
        }
        else if (condition is BoundIsPatternExpression test && types.Capabilities?.AllowsCasePatterns == true)
        {
            if (!jumpIfTrue)
                return emitter.BranchPattern(test, target, syntax, atStatementBoundary);
            var failed = builder.DefineLabel();
            if (!emitter.BranchPattern(test, failed, syntax, atStatementBoundary))
                return false;
            builder.Emit(LinearInstructionKind.Branch, syntax, target);
            builder.Emit(LinearInstructionKind.Label, syntax, failed);
            return true;
        }
        else if (!emitter.BranchValue(condition, atStatementBoundary))
            return false;

        builder.Emit(jumpIfTrue ? LinearInstructionKind.BranchTrue : LinearInstructionKind.BranchFalse, syntax, target);
        return true;
    }

    private bool IsNotNullGuard(BoundIsPatternExpression test) =>
        test.Pattern is BoundNotPattern
        {
            Pattern: BoundConstantPattern
            {
                Designator: null,
                Expression: BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral }
            }
        } && test.Expression.Type is { IsReferenceType: true } input && types.Capabilities is { } target &&
        target.Allows(LinearInstructionKind.ReferenceIsNull) &&
        types.TryType(input, false, out var storage) && target.Allows(storage);
}
