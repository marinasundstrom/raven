using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : BlockLoweringServices
{
    public override BoundNode? VisitBlockStatement(BoundBlockStatement node)
    {
        var compilation = GetCompilation();
        var options = compilation.Options;
        return new BlockLowering(this, this).Lower(node, new ObjectCreationLowering(this, this, compilation),
            new UseDeclarationLowering(compilation, DisposalMode()),
            usesPropagationContract: options.RuntimePropagationContract is not null,
            useExceptionHandling: options.RuntimeDisposalContract is not { UseExceptionHandling: false });
    }

    private UseDisposalMode DisposalMode() => _containingSymbol switch
    {
        LambdaSymbol { IsAsync: true } or MethodSymbol { IsAsync: true } => UseDisposalMode.Blocking,
        _ => UseDisposalMode.Synchronous
    };

    LabelSymbol BlockLoweringServices.CreateBranchLabel(string prefix) => CreateLabel(prefix);

    public override BoundNode? VisitIfStatement(BoundIfStatement node) => new BlockLowering(this, this).LowerIf(node);
}
