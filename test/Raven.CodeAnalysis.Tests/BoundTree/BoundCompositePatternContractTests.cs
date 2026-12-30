using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class BoundCompositePatternContractTests
{
    [Fact]
    public void DictionaryPatternPreservesKeysAndYieldsOuterThenEntryCaptures()
    {
        var input = Make<TypeSymbol>(SymbolKind.Type, "Input");
        var receiver = Make<TypeSymbol>(SymbolKind.Type, "Map");
        var keyType = Make<TypeSymbol>(SymbolKind.Type, "Key");
        var valueType = Make<TypeSymbol>(SymbolKind.Type, "Value");
        var outer = Capture(receiver, "outer");
        var first = Capture(valueType, "first");
        var second = Capture(valueType, "second");
        var key = new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, "a", keyType);
        var child = new BoundDeclarationPattern(valueType, first);
        ImmutableArray<BoundDictionarySubpattern> entries = [
            new(key, child),
            new(new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, "b", keyType),
                new BoundDeclarationPattern(valueType, second))
        ];
        var pattern = new BoundDictionaryPattern(input, receiver, keyType, valueType, outer, entries);
        Assert.Same(input, pattern.Type);
        Assert.Same(input, pattern.InputType);
        Assert.Same(receiver, pattern.ReceiverType);
        Assert.Same(keyType, pattern.KeyType);
        Assert.Same(valueType, pattern.ValueType);
        Assert.Same(outer, pattern.Designator);
        Assert.Equal(entries, pattern.Entries);
        Assert.Equal(new BoundDictionarySubpattern(key, child), pattern.Entries[0]);
        Assert.NotEqual(pattern.Entries[0], pattern.Entries[1]);
        Assert.Equal(new BoundDesignator[] { outer, first, second }, pattern.GetDesignators());
        var discarded = new BoundDictionaryPattern(input, receiver, keyType, valueType, new BoundDiscardDesignator(input), entries);
        Assert.Equal(new BoundDesignator[] { first, second }, discarded.GetDesignators());
        Assert.Empty(new BoundDictionaryPattern(input, receiver, keyType, valueType, null, []).GetDesignators());
        var walker = new DictionaryWalker();
        walker.VisitPattern(pattern);
        Assert.Equal(new BoundNode[] { outer, key, first, entries[1].Key, second }, walker.Visited);
        AssertDefaultDispatch(pattern);
    }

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

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DeconstructionPreservesReceiverNarrowingAndCaptureOrder(bool narrowed)
    {
        var input = Make<TypeSymbol>(SymbolKind.Type, "Input");
        var receiver = Make<TypeSymbol>(SymbolKind.Type, "Receiver");
        TypeSymbol? narrow = narrowed ? receiver : null;
        var method = Make<MethodSymbol>(SymbolKind.Method, "Deconstruct");
        var outer = Capture(input, "outer");
        var first = Capture(receiver, "first");
        var second = Capture(receiver, "second");
        ImmutableArray<BoundPattern> children = [new BoundDeclarationPattern(receiver, first), new BoundDeclarationPattern(receiver, second)];
        var pattern = new BoundDeconstructPattern(input, receiver, narrow, method, children, outer);
        Assert.Same(input, pattern.Type);
        Assert.Same(input, pattern.InputType);
        Assert.Same(receiver, pattern.ReceiverType);
        Assert.Same(narrow, pattern.NarrowedType);
        Assert.Same(method, pattern.DeconstructMethod);
        Assert.Equal(children, pattern.Arguments);
        Assert.Equal(new BoundDesignator[] { outer, first, second }, pattern.GetDesignators());
        var discarded = new BoundDeconstructPattern(input, receiver, narrow, method, children, new BoundDiscardDesignator(input));
        Assert.Equal(new BoundDesignator[] { first, second }, discarded.GetDesignators());
        Assert.Empty(new BoundDeconstructPattern(input, receiver, null, method, []).GetDesignators());
        AssertDefaultDispatch(pattern);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PropertyPatternsPreserveShapeAndOrderedNestedCaptures(bool narrowed)
    {
        var input = Make<TypeSymbol>(SymbolKind.Type, "Input");
        var receiver = Make<TypeSymbol>(SymbolKind.Type, "Receiver");
        TypeSymbol? narrow = narrowed ? receiver : null;
        var member = Make<PropertySymbol>(SymbolKind.Property, "Value");
        var outer = Capture(input, "outer");
        var inner = Capture(receiver, "inner");
        ImmutableArray<BoundPropertySubpattern> properties = [new(member, receiver, new BoundDeclarationPattern(receiver, inner))];
        var pattern = new BoundPropertyPattern(input, receiver, narrow, outer, properties);
        Assert.Same(input, pattern.Type);
        Assert.Same(input, pattern.InputType);
        Assert.Same(receiver, pattern.ReceiverType);
        Assert.Same(narrow, pattern.NarrowedType);
        Assert.Equal(properties, pattern.Properties);
        Assert.Equal(new BoundDesignator[] { outer, inner }, pattern.GetDesignators());
        Assert.Same(inner, Assert.Single(new BoundPropertyPattern(input, receiver, narrow, new BoundDiscardDesignator(input), properties).GetDesignators()));
        Assert.Empty(new BoundPropertyPattern(input, receiver, null, null, []).GetDesignators());
        AssertDefaultDispatch(pattern);
    }

    [Fact]
    public void PropertySubpatternsRetainRecordValueSemanticsAndNodeIdentity()
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "Item");
        var member = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(member, "Equals", new Func<object?[]?, object?>(args => ReferenceEquals(member, args![0])));
        Set(type, "Equals", new Func<object?[]?, object?>(args => ReferenceEquals(type, args![0])));
        var node = new BoundDiscardPattern(type);
        var first = new BoundPropertySubpattern(member, type, node);
        var equal = new BoundPropertySubpattern(member, type, node);
        Assert.True(first == equal);
        Assert.False(first != equal);
        Assert.Equal(first.GetHashCode(), equal.GetHashCode());
        var (actualMember, actualType, actualNode) = first;
        Assert.Same(member, actualMember);
        Assert.Same(type, actualType);
        Assert.Same(node, actualNode);
        var changed = first with { Pattern = new BoundDiscardPattern(type) };
        Assert.NotEqual(first, changed);
        Assert.Same(node, first.Pattern);
        Assert.Same(member, changed.Member);
    }

    [Fact]
    public void PropertySubpatternEqualityUsesTheMemberSymbolContract()
    {
        var firstMember = System.Reflection.DispatchProxy.Create<Symbol, ConstantHashSymbolProxy>();
        var secondMember = System.Reflection.DispatchProxy.Create<Symbol, ConstantHashSymbolProxy>();
        var equals = new Func<object?[]?, object?>(args =>
            ReferenceEquals(args![0], firstMember) || ReferenceEquals(args[0], secondMember));
        Set(firstMember, "Equals", equals);
        Set(secondMember, "Equals", equals);
        var type = Make<TypeSymbol>(SymbolKind.Type, "Item");
        var node = new BoundDiscardPattern(type);
        var first = new BoundPropertySubpattern(firstMember, type, node);
        var second = new BoundPropertySubpattern(secondMember, type, node);
        Assert.NotSame(firstMember, secondMember);
        Assert.True(first == second);
        Assert.True(second == first);
        Assert.Equal(first.GetHashCode(), second.GetHashCode());
    }

    public class ConstantHashSymbolProxy : Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture.IdentityProxy
    {
        public override int GetHashCode() => 17;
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

    private sealed class DictionaryWalker : BoundTreeWalker
    {
        public List<BoundNode> Visited { get; } = [];

        public override void VisitDesignator(BoundDesignator node) => Visited.Add(node);
        public override void VisitExpression(BoundExpression node) => Visited.Add(node);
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
