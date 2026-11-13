using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class BoundCompositePatternContractTests
{
    [Fact]
    public void CasePatternPreservesSymbolsAndYieldsOuterThenNestedCaptures()
    {
        var type = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Case");
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGet");
        var outer = Capture(type, "outer");
        var inner = Capture(type, "inner");
        var child = new BoundDeclarationPattern(type, inner);
        var pattern = new BoundCasePattern(type, method, [child], outer);
        Assert.Same(type, pattern.Type);
        Assert.Same(type, pattern.CaseSymbol);
        Assert.Same(method, pattern.TryGetMethod);
        Assert.Equal(new BoundDesignator[] { outer, inner }, pattern.GetDesignators());
        Assert.Equal(new BoundDesignator[] { inner }, new BoundCasePattern(type, method, [child], new BoundDiscardDesignator(type)).GetDesignators());
        Assert.Empty(new BoundCasePattern(type, method, []).GetDesignators());
        AssertDefaultDispatch(pattern);
    }

    [Fact]
    public void PositionalPatternDefaultsArePerElementAndExplicitShapeIsPreserved()
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "Tuple");
        var inner = Capture(type, "inner");
        ImmutableArray<BoundPattern> elements = [new BoundDeclarationPattern(type, inner), new BoundDiscardPattern(type)];
        var pattern = new BoundPositionalPattern(type, elements);
        Assert.Equal(new[] { 1, 1 }, pattern.ElementWidths);
        Assert.All(pattern.ElementKinds, kind => Assert.Equal(BoundPositionalPattern.SequenceElementKind.Single, kind));
        Assert.Equal(-1, pattern.RestIndex);
        Assert.False(pattern.IsSequence);
        Assert.Same(inner, Assert.Single(pattern.GetDesignators()));
        var outer = Capture(type, "outer");
        var explicitPattern = new BoundPositionalPattern(type, elements, outer, restIndex: 1,
            elementWidths: [2, 0], elementKinds: [BoundPositionalPattern.SequenceElementKind.FixedSegment, BoundPositionalPattern.SequenceElementKind.RestSegment], isSequence: true);
        Assert.Equal(new[] { 2, 0 }, explicitPattern.ElementWidths);
        Assert.Equal(1, explicitPattern.RestIndex);
        Assert.True(explicitPattern.IsSequence);
        Assert.Equal(new BoundDesignator[] { outer, inner }, explicitPattern.GetDesignators());
        AssertDefaultDispatch(explicitPattern);
    }

    [Fact]
    public void EmptyPositionalPatternHasNoSyntheticElementsOrCaptures()
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "Tuple");
        var pattern = new BoundPositionalPattern(type, [], new BoundDiscardDesignator(type));
        Assert.Empty(pattern.Elements);
        Assert.Empty(pattern.ElementWidths);
        Assert.Empty(pattern.ElementKinds);
        Assert.Empty(pattern.GetDesignators());
    }

    private static BoundSingleVariableDesignator Capture(TypeSymbol type, string name)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, name);
        Set(local, "get_Type", type);
        return new BoundSingleVariableDesignator(local);
    }

    private static void AssertDefaultDispatch(BoundPattern pattern)
    {
        var visitor = new Visitor();
        pattern.Accept(visitor);
        Assert.Same(pattern, visitor.Node);
        Assert.Same(pattern, pattern.Accept(new ResultVisitor()));
    }

    private sealed class Visitor : BoundTreeVisitor
    {
        public BoundNode? Node { get; private set; }
        public override void DefaultVisit(BoundNode node) => Node = node;
    }

    private sealed class ResultVisitor : BoundTreeVisitor<BoundNode>
    {
        public override BoundNode DefaultVisit(BoundNode node) => node;
    }
}
