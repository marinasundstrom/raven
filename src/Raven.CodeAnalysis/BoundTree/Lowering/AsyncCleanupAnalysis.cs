namespace Raven.CodeAnalysis;

// A use declaration must survive until await rewriting. An already expanded
// finally only needs returns to leave its region before publishing completion.
internal sealed class AsyncCleanupAnalysis : BoundTreeWalker
{
    private bool _hasFinally;

    internal bool HasUsingDeclaration { get; private set; }
    internal bool DeferCompletion => HasUsingDeclaration || _hasFinally;

    internal static AsyncCleanupAnalysis Inspect(BoundBlockStatement body)
    {
        var analysis = new AsyncCleanupAnalysis();
        analysis.VisitBlockStatement(body);
        return analysis;
    }

    public override void VisitFunctionExpression(BoundFunctionExpression node) { }
    public override void VisitFunctionStatement(BoundFunctionStatement node) { }

    public override void VisitBlockStatement(BoundBlockStatement node)
    {
        foreach (var statement in node.Statements)
        {
            if (HasUsingDeclaration)
                break;
            VisitStatement(statement);
        }
    }

    public override void VisitLocalDeclarationStatement(BoundLocalDeclarationStatement node)
    {
        if (node.IsUsing)
            HasUsingDeclaration = true;
        else
            base.VisitLocalDeclarationStatement(node);
    }

    public override void VisitTryStatement(BoundTryStatement node)
    {
        _hasFinally |= node.FinallyBlock is not null;
        base.VisitTryStatement(node);
    }
}
