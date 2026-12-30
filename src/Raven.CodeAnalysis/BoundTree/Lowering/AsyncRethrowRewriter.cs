using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal sealed class AsyncRethrowRewriter(
    DotNetExceptionDispatch dispatch,
    LocalSymbol dispatchInfo,
    TypeSymbol exceptionType) : BoundTreeRewriter
{
    internal static bool ContainsRethrow(BoundBlockStatement block)
    {
        var finder = new Finder();
        finder.VisitBlockStatement(block);
        return finder.Found;
    }

    public override BoundNode? VisitCatchClause(BoundCatchClause node) => node;
    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;
    public override BoundNode? VisitFunctionStatement(BoundFunctionStatement node) => node;

    public override BoundNode? VisitThrowStatement(BoundThrowStatement node)
        => node.Expression is null ? dispatch.Rethrow(dispatchInfo, exceptionType) : base.VisitThrowStatement(node);

    private sealed class Finder : BoundTreeWalker
    {
        internal bool Found { get; private set; }

        public override void VisitBlockStatement(BoundBlockStatement node)
        {
            foreach (var statement in node.Statements)
            {
                if (Found)
                    break;
                VisitStatement(statement);
            }
        }

        public override void VisitThrowStatement(BoundThrowStatement node)
        {
            if (node.Expression is null)
                Found = true;
            else
                base.VisitThrowStatement(node);
        }

        public override void VisitCatchClause(BoundCatchClause node) { }
        public override void VisitFunctionExpression(BoundFunctionExpression node) { }
        public override void VisitFunctionStatement(BoundFunctionStatement node) { }
    }
}
