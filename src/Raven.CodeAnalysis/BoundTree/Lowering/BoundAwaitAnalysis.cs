namespace Raven.CodeAnalysis;

internal sealed class BoundAwaitAnalysis : BoundTreeWalker
{
    private bool _found;

    internal static bool ContainsAwait(BoundNode node)
    {
        ArgumentNullException.ThrowIfNull(node);
        var finder = new BoundAwaitAnalysis();
        finder.Visit(node);
        return finder._found;
    }

    public override void VisitStatement(BoundStatement statement)
    {
        if (!_found)
            base.VisitStatement(statement);
    }

    public override void VisitExpression(BoundExpression node)
    {
        if (!_found)
            base.VisitExpression(node);
    }

    public override void VisitBlockStatement(BoundBlockStatement node)
    {
        foreach (var statement in node.Statements)
        {
            if (_found)
                break;
            VisitStatement(statement);
        }
    }

    public override void VisitLocalDeclarationStatement(BoundLocalDeclarationStatement node)
    {
        foreach (var declarator in node.Declarators)
        {
            if (_found)
                break;
            VisitVariableDeclarator(declarator);
        }
    }

    // Nested functions have their own suspension points.
    public override void VisitFunctionExpression(BoundFunctionExpression node) { }
    public override void VisitFunctionStatement(BoundFunctionStatement node) { }

    public override void VisitAwaitExpression(BoundAwaitExpression node) => _found = true;

    public override void VisitForStatement(BoundForStatement node)
    {
        if (node.Iteration.Kind == ForIterationKind.Async)
            _found = true;
        else
            base.VisitForStatement(node);
    }

    public override void VisitYieldStatement(BoundYieldStatement node)
    {
        if (node.Iteration?.Kind == ForIterationKind.Async)
            _found = true;
        else
            base.VisitYieldStatement(node);
    }

    public override void VisitYieldExpression(BoundYieldExpression node)
    {
        if (node.Iteration?.Kind == ForIterationKind.Async)
            _found = true;
        else
            base.VisitYieldExpression(node);
    }
}
