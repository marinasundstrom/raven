namespace Raven.CodeAnalysis;

// Nested callables own their transfers. Both state machines use the same
// scoped targets, but each chooses how to store and clean up for-loop state.
internal abstract class StateMachineLoopRewriter : BoundTreeRewriter, LoopLoweringServices
{
    private readonly LoopLowering loops;

    protected StateMachineLoopRewriter() => loops = new LoopLowering(this, this);

    public abstract LabelSymbol CreateLoopLabel(string prefix);
    public abstract bool CanExpand(BoundForStatement node);
    public abstract BoundStatement ExpandFor(BoundForStatement node, LabelSymbol end, LabelSymbol next);

    protected BoundStatement VisitLoopBody(BoundStatement body, LabelSymbol end, LabelSymbol next)
        => loops.VisitBody(body, end, next);

    public BoundStatement VisitRetainedFor(BoundForStatement node) => (BoundStatement)base.VisitForStatement(node)!;

    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;
    public override BoundNode? VisitFunctionStatement(BoundFunctionStatement node) => node;
    public override BoundNode? VisitLabeledStatement(BoundLabeledStatement node)
        => loops.RewriteLabeled(node, false) ?? base.VisitLabeledStatement(node);
    public override BoundNode? VisitForStatement(BoundForStatement node) => loops.RewriteFor(node);
    public override BoundNode? VisitWhileStatement(BoundWhileStatement node) => loops.RewriteWhile(node);
    public override BoundNode? VisitLoopStatement(BoundLoopStatement node) => loops.RewriteLoop(node);
    public override BoundNode? VisitBreakStatement(BoundBreakStatement node)
        => loops.Transfer(node.TargetLabel, false) ?? base.VisitBreakStatement(node);
    public override BoundNode? VisitContinueStatement(BoundContinueStatement node)
        => loops.Transfer(node.TargetLabel, true) ?? base.VisitContinueStatement(node);
    public override BoundNode? VisitBreakExpression(BoundBreakExpression node)
        => loops.TransferExpression(node.TargetLabel, false, node.Type!) ?? base.VisitBreakExpression(node);
    public override BoundNode? VisitContinueExpression(BoundContinueExpression node)
        => loops.TransferExpression(node.TargetLabel, true, node.Type!) ?? base.VisitContinueExpression(node);
}
