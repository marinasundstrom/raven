namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : BlockLoweringServices
{
    public override BoundNode? VisitBlockStatement(BoundBlockStatement node)
    {
        return new BlockLowering(this, this).Lower(node, ObjectCreation,
            new UseDeclarationLowering(_context, DisposalMode()),
            usesPropagationContract: _context.HasPropagationContract,
            useExceptionHandling: _context.DisposalContract is not { UseExceptionHandling: false });
    }

    private UseDisposalMode DisposalMode() => _containingSymbol switch
    {
        MethodSymbol { IsAsync: true } => UseDisposalMode.Blocking,
        _ => UseDisposalMode.Synchronous
    };

    LabelSymbol BlockLoweringServices.CreateBranchLabel(string prefix) => CreateLabel(prefix);

    public override BoundNode? VisitIfStatement(BoundIfStatement node) => new BlockLowering(this, this).LowerIf(node);
}
