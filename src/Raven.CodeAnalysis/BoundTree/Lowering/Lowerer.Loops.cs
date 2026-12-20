namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : LoopLoweringServices
{
    // Array and signed-range expansion belong to the bounded portable emitter. Ordinary .NET
    // lowering retains for-loops for its established iteration/closure handling.
    private bool _lowerPortableArrays;
    private bool _lowerPortableRanges;

    internal static BoundBlockStatement LowerPortableLoops(MethodSymbol owner, BoundBlockStatement body, bool arrays, bool ranges)
    {
        if (owner.ContainingAssembly is not Symbols.SourceAssemblySymbol { Services: PortableLoopContext context })
            return body;

        return LowerPortableLoops(owner, context, body, arrays, ranges);
    }

    internal static BoundBlockStatement LowerPortableLoops(MethodSymbol owner, PortableLoopContext context,
        BoundBlockStatement body, bool arrays, bool ranges)
    {
        var lowerer = new Lowerer(owner, context, null) { _lowerPortableArrays = arrays, _lowerPortableRanges = ranges };
        return (BoundBlockStatement)new PortableLoopRewriter(lowerer).VisitStatement(body);
    }

    private sealed class PortableLoopRewriter(Lowerer lowerer) : BoundTreeRewriter
    {
        public override BoundNode? VisitForStatement(BoundForStatement node)
            => lowerer.CanLowerPortableFor(node) ? lowerer.Loops.ExpandFor(node) : base.VisitForStatement(node);

        public override BoundNode? VisitLabeledStatement(BoundLabeledStatement node)
            => lowerer.Loops.RewriteLabeled(node, forOnly: true) ?? base.VisitLabeledStatement(node);

        // Function bodies are planned separately under their own symbol and scope.
        public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;
    }

    private LoopLowering? _loops;
    private LoopLowering Loops => _loops ??= new LoopLowering(this, this);

    LabelSymbol LoopLoweringServices.CreateLoopLabel(string prefix) => CreateLabel(prefix);

    bool LoopLoweringServices.CanExpand(BoundForStatement node) => CanLowerPortableFor(node);

    BoundStatement LoopLoweringServices.VisitRetainedFor(BoundForStatement node)
        => (BoundStatement)base.VisitForStatement(node)!;

    public override BoundNode? VisitForStatement(BoundForStatement node) => Loops.RewriteFor(node);

    public override BoundNode? VisitWhileStatement(BoundWhileStatement node) => Loops.RewriteWhile(node);

    public override BoundNode? VisitLoopStatement(BoundLoopStatement node) => Loops.RewriteLoop(node);

    public override BoundNode? VisitLabeledStatement(BoundLabeledStatement node)
        => Loops.RewriteLabeled(node, forOnly: false) ?? base.VisitLabeledStatement(node);

    public override BoundNode? VisitBreakStatement(BoundBreakStatement node)
        => Loops.Transfer(node.TargetLabel, isContinue: false) ?? base.VisitBreakStatement(node);

    public override BoundNode? VisitContinueStatement(BoundContinueStatement node)
        => Loops.Transfer(node.TargetLabel, isContinue: true) ?? base.VisitContinueStatement(node);

    public override BoundNode? VisitBreakExpression(BoundBreakExpression node)
        => Loops.TransferExpression(node.TargetLabel, false, node.Type!);

    public override BoundNode? VisitContinueExpression(BoundContinueExpression node)
        => Loops.TransferExpression(node.TargetLabel, true, node.Type!);
}
