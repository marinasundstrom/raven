using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class BoundSyntaxMappingTests
{
    private readonly TypeSymbol _type = Named("Core", "Item");
    private readonly BoundSyntaxMap _map = new();

    [Fact]
    public void DefaultUnionArgumentsBehaveAsAnEmptyChildList()
    {
        var type = Named("Core", "Case");
        var value = new BoundUnionCaseExpression(type, type, null, default);
        var syntax = SyntaxTree.ParseText("let x = 1").GetRoot();
        _map.RegisterLowered(value, syntax);
        Assert.Same(syntax, _map.GetSyntax(value));
        Assert.Null(_map.Find(value, syntax.DescendantNodes().OfType<LiteralExpressionSyntax>().Single()));
    }

    [Fact]
    public void ImmutableUnionArgumentsParticipateInModelMappings()
    {
        var tree = SyntaxTree.ParseText("let x = 1");
        var root = tree.GetRoot();
        var model = new SemanticModel(Compilation.Create("Mapping", [tree]), tree);
        var type = Named("Core", "Case");
        var leaf = Leaf();
        var value = new BoundUnionCaseExpression(type, type, null, [leaf]);
        model.RegisterLoweredSyntaxMappings(value, root);
        Assert.Same(root, model.GetSyntax(value));
        Assert.Same(root, model.GetSyntax(leaf));
        Assert.Null(model.GetOriginalSyntax(leaf));
    }

    [Fact]
    public void OriginalAndLoweredMappingsAreIndependentAndPreferOriginalSyntax()
    {
        var root = SyntaxTree.ParseText("let x = 1").GetRoot();
        var literal = root.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var node = Leaf();
        Assert.Null(_map.GetSyntax(null));
        Assert.Null(_map.GetOriginalSyntax(null));
        _map.RegisterLowered(node, root);
        _map.RegisterLowered(node, literal);
        Assert.Same(root, _map.GetSyntax(node));
        Assert.Null(_map.GetOriginalSyntax(node));
        _map.RegisterOriginal(node, literal);
        Assert.Same(literal, _map.GetSyntax(node));
        Assert.Same(literal, _map.GetOriginalSyntax(node));
        _map.RemoveOriginal(node);
        Assert.Same(root, _map.GetSyntax(node));
        _map.RegisterLowered(node, literal, replaceRoot: true);
        Assert.Same(literal, _map.GetSyntax(node));
        _map.RemoveLowered(node);
        Assert.Null(_map.GetSyntax(node));
    }

    [Fact]
    public void LookupAcceptsEquivalentNodesOnlyInTheSameTree()
    {
        const string source = "let x = 42";
        static SyntaxNode Literal(SyntaxTree tree) =>
            tree.GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var tree = SyntaxTree.ParseText(source);
        var leaf = Leaf();
        var root = new BoundBlockStatement([new BoundReturnStatement(leaf)]);
        _map.RegisterOriginal(leaf, Literal(tree));
        Assert.Same(leaf, _map.Find(root, Literal(tree)));
        Assert.Null(_map.Find(root, Literal(SyntaxTree.ParseText(source))));
    }

    [Fact]
    public void PropagationPrefersContainedThenLongerThenEarlierChildren()
    {
        var root = SyntaxTree.ParseText("let x = 123456\nlet y = (1, 22, 33)").GetRoot();
        var fallback = root.DescendantNodes().OfType<TupleExpressionSyntax>().Single();
        var literals = root.DescendantNodes().OfType<LiteralExpressionSyntax>().ToArray();
        Assert.Equal(4, literals.Length);
        var nodes = literals.Select(syntax =>
        {
            var node = Leaf();
            _map.RegisterOriginal(node, syntax);
            return node;
        }).ToArray();
        var unknown = Leaf();
        var tuple = new BoundTupleExpression([unknown, nodes[0], nodes[3], nodes[1], nodes[2]], _type);
        var statement = new BoundReturnStatement(tuple);
        var block = new BoundBlockStatement([statement]);
        _map.RegisterLowered(block, fallback);
        Assert.Same(fallback, _map.GetSyntax(block));
        Assert.Same(fallback, _map.GetSyntax(unknown));
        Assert.Same(literals[2], _map.GetSyntax(tuple));
        Assert.Same(literals[2], _map.GetSyntax(statement));
        Assert.Null(_map.GetOriginalSyntax(statement));
    }

    [Fact]
    public void CyclesDoNotHideLaterSourceChildrenOrLoopDuringLookup()
    {
        var root = SyntaxTree.ParseText("let x = 1").GetRoot();
        var literal = root.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var leaf = Leaf();
        _map.RegisterOriginal(leaf, literal);
        var elements = new List<BoundExpression>();
        var cycle = new BoundTupleExpression(elements, _type);
        elements.Add(cycle);
        elements.Add(leaf);
        var statement = new BoundReturnStatement(cycle);
        Assert.Same(leaf, _map.Find(statement, literal));
        _map.RegisterLowered(statement, root);
        Assert.Same(literal, _map.GetSyntax(cycle));
        Assert.Same(cycle, _map.Find(statement, literal));
        Assert.Null(_map.Find(statement, SyntaxTree.ParseText("let x = 2").GetRoot()));
    }

    [Fact]
    public void DeeplyNestedLoweredNodesRetainTheOriginalLeaf()
    {
        var root = SyntaxTree.ParseText("let x = 1").GetRoot();
        var literal = root.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var leaf = Leaf();
        _map.RegisterOriginal(leaf, literal);
        BoundExpression current = leaf;
        for (var depth = 0; depth < 10_000; depth++)
            current = new BoundTupleExpression([current], _type);

        var statement = new BoundReturnStatement(current);
        Assert.Same(leaf, _map.Find(statement, literal));
        _map.RegisterLowered(statement, root);
        Assert.Same(literal, _map.GetSyntax(current));
        Assert.Same(current, _map.Find(statement, literal));
    }

    private BoundUnitExpression Leaf() => new(_type);
}
