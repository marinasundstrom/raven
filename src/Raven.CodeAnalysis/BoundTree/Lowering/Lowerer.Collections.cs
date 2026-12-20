using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitCollectionExpression(BoundCollectionExpression node)
    {
        var collection = (BoundCollectionExpression)base.VisitCollectionExpression(node)!;
        if (collection.Type is not IArrayTypeSymbol array ||
            collection.Elements.Any(e => e is BoundSpreadElement or BoundCollectionComprehensionExpression))
            return collection;
        var finder = new ArrayInitializerExitFinder();
        finder.VisitExpression(collection);
        if (!finder.Found) return collection;

        // A block also tells the enclosing invocation to spill earlier arguments.
        var compilation = GetCompilation();
        var statements = new List<BoundStatement>();
        var values = new List<BoundExpression>();
        foreach (var element in collection.Elements)
        {
            var local = CreateTempLocal("arrayItem", array.ElementType, isMutable: false);
            statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, element)]));
            values.Add(new BoundLocalAccess(local));
        }
        statements.Add(new BoundExpressionStatement(collection.Update(array, values, collection.CollectionSymbol, collection.Reason)));
        return compilation.BoundNodeFactory.CreateBlockExpression(statements);
    }

    private sealed class ArrayInitializerExitFinder : BoundTreeWalker
    {
        internal bool Found { get; private set; }
        public override void VisitReturnStatement(BoundReturnStatement node) => Found = true;
        public override void VisitReturnExpression(BoundReturnExpression node) => Found = true;
        public override void VisitThrowStatement(BoundThrowStatement node) => Found = true;
        public override void VisitFunctionExpression(BoundFunctionExpression node) { }
    }

    public override BoundNode? VisitDictionaryExpression(BoundDictionaryExpression node)
    {
        var type = (ITypeSymbol)VisitSymbol(node.Type)!;
        var elements = node.Elements.Select(VisitDictionaryElement).ToArray();
        var collectionSymbol = (ISymbol?)VisitSymbol(node.CollectionSymbol);

        return node.Update(type, elements, collectionSymbol, node.Reason);
    }

    private DictionaryElementBinding VisitDictionaryElement(DictionaryElementBinding element)
    {
        return element switch
        {
            DictionaryEntryBinding entry => new DictionaryEntryBinding(
                (BoundExpression)Visit(entry.Key)!,
                (BoundExpression)Visit(entry.Value)!),
            DictionarySpreadBinding spread => new DictionarySpreadBinding(
                (BoundExpression)Visit(spread.Expression)!),
            DictionaryComprehensionBinding comprehension => new DictionaryComprehensionBinding(
                (BoundExpression)Visit(comprehension.Source)!,
                comprehension.IterationLocal,
                (BoundExpression?)Visit(comprehension.Condition),
                (BoundExpression)Visit(comprehension.KeySelector)!,
                (BoundExpression)Visit(comprehension.ValueSelector)!,
                comprehension.KeyType,
                comprehension.ValueType),
            _ => element
        };
    }
}
