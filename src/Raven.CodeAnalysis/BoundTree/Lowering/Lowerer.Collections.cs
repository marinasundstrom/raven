namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitCollectionExpression(BoundCollectionExpression node)
    {
        var collection = (BoundCollectionExpression)base.VisitCollectionExpression(node)!;
        if (collection.Type is not ArrayTypeSymbol array ||
            collection.Elements.Any(e => e is BoundSpreadElement or BoundCollectionComprehensionExpression))
            return collection;
        var finder = new ArrayInitializerExitFinder();
        finder.VisitExpression(collection);
        if (!finder.Found) return collection;

        // A block also tells the enclosing invocation to spill earlier arguments.
        var statements = new List<BoundStatement>();
        var values = new List<BoundExpression>();
        foreach (var element in collection.Elements)
        {
            var local = CreateTempLocal("arrayItem", array.ElementType, isMutable: false);
            statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, element)]));
            values.Add(new BoundLocalAccess(local));
        }
        statements.Add(new BoundExpressionStatement(collection.Update(array, values, collection.CollectionSymbol, collection.Reason)));
        return new BoundBlockExpression(statements, _context.UnitTypeSymbol);
    }

    private sealed class ArrayInitializerExitFinder : BoundTreeWalker
    {
        internal bool Found { get; private set; }
        public override void VisitReturnStatement(BoundReturnStatement node) => Found = true;
        public override void VisitReturnExpression(BoundReturnExpression node) => Found = true;
        public override void VisitThrowStatement(BoundThrowStatement node) => Found = true;
        public override void VisitFunctionExpression(BoundFunctionExpression node) { }
    }

    public override BoundNode? VisitDictionaryExpression(BoundDictionaryExpression node) =>
        new DictionaryLowering(this).Lower(node, visitSymbols: true);
}
