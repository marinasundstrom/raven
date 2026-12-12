namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : ScopeExitServices
{
    // Run after propagation and structural control flow, before optimization erases scopes.
    private BoundNode RewriteScopeExitCleanup(BoundNode body)
        => ScopeExitCleanupRewriter.Rewrite(this, body);

    LocalSymbol ScopeExitServices.CreateTemporary(string name, TypeSymbol type)
        => CreateTempLocal(name, type, isMutable: false);

    LabelSymbol ScopeExitServices.CreateSkipLabel() => CreateLabel("useSkipCleanup");

    BoundStatement? ScopeExitServices.LowerCleanup(BoundVariableDeclarator resource)
    {
        var cleanup = new UseDeclarationLowering(GetCompilation(), DisposalMode()).Cleanup(resource);
        return cleanup is null ? null : (BoundStatement)VisitStatement(cleanup)!;
    }
}
