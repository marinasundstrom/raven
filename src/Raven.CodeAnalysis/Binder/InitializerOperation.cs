namespace Raven.CodeAnalysis;

// Preserve overload selection and conversions while keeping the source operand
// independently available to operations and flow analysis.
internal sealed class InitializerOperation(BoundExpression receiver, BoundExpression operand, BoundExpression assignment)
{
    internal BoundExpression Apply(BoundExpression instance, BoundExpression value) =>
        (BoundExpression)new Substitute(receiver, instance, operand, value).Visit(assignment)!;

    private sealed class Substitute(BoundExpression receiver, BoundExpression instance,
        BoundExpression operand, BoundExpression value) : BoundTreeRewriter
    {
        public override BoundNode? Visit(BoundNode? node)
        {
            if (ReferenceEquals(node, receiver))
                return instance;
            if (ReferenceEquals(node, operand))
                return value;
            return base.Visit(node);
        }
    }
}
