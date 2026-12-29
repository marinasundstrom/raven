using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class BoundWalkerPatternTests
{
    [Fact]
    public void VisitsNestedPatternOperandsInSourceOrder()
    {
        var type = Named("Core", "Example.Value");
        var method = Make<MethodSymbol>(SymbolKind.Method, "Extract");
        var member = Make<PropertySymbol>(SymbolKind.Property, "Value");
        var designator = new BoundDiscardDesignator(type);
        BoundConstantPattern Constant(int value) =>
            new(new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, type));

        var deconstruction = new BoundDeconstructPattern(type, type, null, method, [Constant(2), Constant(3)]);
        var positional = new BoundPositionalPattern(type, [Constant(1), deconstruction]);
        var property = new BoundPropertyPattern(type, type, null, designator, [new(member, type, positional)]);
        var pattern = new BoundCasePattern(Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Case"), method, [property, Constant(4)]);

        var walker = new RecordingWalker();
        walker.Visit(pattern);
        Assert.Equal<object>([designator, 1, 2, 3, 4], walker.Visited);
    }

    [Fact]
    public void VariableIsALeafEvenWithACustomDefaultVisit()
    {
        var variable = Make<LocalSymbol>(SymbolKind.Local, "item");
        Set(variable, "get_Type", Named("Core", "Example.Value"));
        var walker = new RecordingWalker();
        walker.Visit(new BoundVariableExpression(variable));
        Assert.Empty(walker.Visited);
    }

    private sealed class RecordingWalker : BoundTreeWalker
    {
        public List<object> Visited { get; } = [];

        public override void DefaultVisit(BoundNode node) => Visited.Add(node);
        public override void VisitDesignator(BoundDesignator node) => Visited.Add(node);
        public override void VisitLiteralExpression(BoundLiteralExpression node) => Visited.Add(node.Value!);
    }
}
