using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ComprehensionBindingTests
{
    [Theory]
    [InlineData(0, int.MaxValue, true, 2147483647L)]
    [InlineData(0, int.MaxValue, false, 2147483648L)]
    [InlineData(4, 2, false, 0L)]
    [InlineData('a', 'z', false, 26L)]
    [InlineData(ulong.MaxValue, ulong.MaxValue, false, 1L)]
    public void ConstantRangeLengthUsesWideArithmetic(object start, object end, bool exclusive, long expected)
    {
        var services = new Services();
        var spread = Range(services, start, end, exclusive);
        Assert.Equal((Int128)expected, CollectionLength.Measure(services, [spread]));
    }

    [Fact]
    public void FullSignedRangePlusAnotherElementDoesNotWrap()
    {
        var services = new Services();
        var spread = Range(services, long.MinValue, long.MaxValue, false);
        var count = CollectionLength.Measure(services, [spread, new BoundTypeExpression(services.Item)]);
        Assert.Equal((Int128)ulong.MaxValue + 2, count);
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void FilteredOrFromEndRangeDoesNotPromiseLength(bool filtered, bool fromEnd)
    {
        var services = new Services();
        var spread = Range(services, 0, 3, true, filtered, fromEnd);
        Assert.Null(CollectionLength.Measure(services, [spread]));
    }

    [Fact]
    public void FixedArraySpreadAddsItsEntireLength()
    {
        var services = new Services();
        var type = Make<ArrayTypeSymbol>(SymbolKind.Type, "Values", TypeKind.Array);
        Set(type, "get_Rank", 1);
        Set(type, "get_FixedLength", int.MaxValue);
        var spread = new BoundSpreadElement(new BoundTypeExpression(type));
        Assert.Equal((Int128)int.MaxValue + 1, CollectionLength.Measure(services, [spread, new BoundTypeExpression(services.Item)]));
    }

    private static BoundSpreadElement Range(Services services, object start, object end, bool exclusive,
        bool filtered = false, bool fromEnd = false)
    {
        var type = services.Item;
        var local = Make<LocalSymbol>(SymbolKind.Local, "item");
        Set(local, "get_Type", type);
        BoundIndexExpression Endpoint(object value, bool reverse)
            => new(new BoundLiteralExpression(value is char ? BoundLiteralExpressionKind.CharLiteral : BoundLiteralExpressionKind.NumericLiteral,
                value, type), reverse, type);
        var range = new BoundRangeExpression(Endpoint(start, false), Endpoint(end, fromEnd), type, exclusive);
        return new BoundSpreadElement(new BoundCollectionComprehensionExpression(type, range, local,
            filtered ? new BoundTypeExpression(type) : null, new BoundLocalAccess(local), type));
    }

    [Fact]
    public void InferenceAndTargetTypingShareOnlyTheSameDeclarationAndType()
    {
        var services = new Services();
        var syntax = Parse<DictionaryComprehensionElementSyntax>("for x in values if keep => key: value");
        var first = BindDictionary(services, syntax, services.Item, false);
        Assert.Equal(["register", "filter", "key", "value"], services.Events);
        services.Events.Clear();
        var second = BindDictionary(services, syntax, services.Item, true);
        Assert.Same(first.Local, second.Local);
        Assert.Equal(["register", "filter", "key", "convert key", "value", "convert value"], services.Events);
        Assert.Same(services.Key, second.Selector.Type);
        Assert.Same(services.Value, second.Value!.Type);
        var other = Parse<DictionaryComprehensionElementSyntax>("for x in values if keep => key: value");
        Assert.NotSame(first.Local, BindDictionary(services, other, services.Item, false).Local);
        Assert.NotSame(first.Local, BindDictionary(services, syntax, services.Value, false).Local);
        Assert.Equal(2, services.Declarations.DeclaredLocals.Length);
    }

    [Theory]
    [InlineData("for let (x, y) in pairs if keep => x", true)]
    [InlineData("for _ in pairs if keep => x", false)]
    public void PatternFilterPrecedesGuardAndCollectionSelector(string source, bool pattern)
    {
        var services = new Services();
        var syntax = Parse<CollectionComprehensionElementSyntax>(source);
        var diagnostics = new DiagnosticBag();
        var body = ComprehensionBinding.Bind(services, diagnostics, syntax, syntax.BindingKeyword, syntax.Target,
            services.Item, syntax.Condition, syntax.Selector, services.Value, null, null);
        Assert.True(diagnostics.IsEmpty);
        Assert.Equal<string>(pattern ? ["pattern", "filter", "combine", "x"] : ["filter", "x"], services.Events);
        Assert.NotNull(body.Condition);
        Assert.Same(services.Value, body.Selector.Type);
        Assert.Null(body.Value);
        Assert.Empty(services.Declarations.DeclaredLocals);
    }

    private static T Parse<T>(string source) where T : CollectionElementSyntax
        => SyntaxTree.ParseText($"let result = [{source}]").GetRoot().DescendantNodes().OfType<T>().Single();

    private static ComprehensionBody BindDictionary(Services services, DictionaryComprehensionElementSyntax syntax,
        TypeSymbol item, bool typed)
    {
        var diagnostics = new DiagnosticBag();
        var result = ComprehensionBinding.Bind(services, diagnostics, syntax, syntax.BindingKeyword, syntax.Target,
            item, syntax.Condition, syntax.KeySelector, typed ? services.Key : null, syntax.ValueSelector, typed ? services.Value : null);
        Assert.True(diagnostics.IsEmpty);
        return result;
    }

    private sealed class Services : ComprehensionServices, CollectionLengthServices
    {
        public object? EndpointValue(BoundExpression expression) => Assert.IsType<BoundLiteralExpression>(expression).Value;

        public BlockDeclarationState Declarations { get; } = new();
        public TypeSymbol Item { get; } = Named("A", "Example.Item");
        public TypeSymbol Key { get; } = Named("A", "Example.Key");
        public TypeSymbol Value { get; } = Named("A", "Example.Value");
        public List<string> Events { get; } = [];

        public LocalSymbol CreateIterationLocal(string? name, TypeSymbol type, SyntaxNode syntax)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name ?? "slot");
            Set(local, "get_Type", type);
            Set(local, "get_DeclaringSyntaxReferences", ImmutableArray.Create(syntax.GetReference()));
            return local;
        }

        public void Register(IdentifierNameSyntax syntax, LocalSymbol local) => Events.Add("register");

        public BoundExpression BindPatternFilter(SyntaxToken keyword, PatternSyntax syntax, LocalSymbol local)
        {
            Assert.Equal(SyntaxKind.LetKeyword, keyword.Kind);
            Events.Add("pattern");
            return new BoundTypeExpression(Item);
        }

        public BoundExpression BindFilter(ExpressionSyntax syntax)
        {
            Events.Add("filter");
            return new BoundTypeExpression(Key);
        }

        public BoundExpression CombineFilters(BoundExpression pattern, BoundExpression filter)
        {
            Assert.Same(Item, pattern.Type);
            Assert.Same(Key, filter.Type);
            Events.Add("combine");
            return filter;
        }

        public BoundExpression BindSelector(ExpressionSyntax syntax, TypeSymbol? target)
        {
            Events.Add(syntax.ToString().Trim());
            return new BoundTypeExpression(target ?? Item);
        }

        public BoundExpression ConvertSelector(ExpressionSyntax syntax, BoundExpression expression, TypeSymbol target)
        {
            Events.Add("convert " + syntax.ToString().Trim());
            return expression;
        }
    }
}
