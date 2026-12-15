using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class CollectionExpressionBindingTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BuilderTakesPriorityOverConstructibleAddTarget(bool useBuilder)
    {
        var services = new Services { UseBuilder = useBuilder };
        var target = services.Provider;
        Set(target, "get_IsUnion", false);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "item");
        Set(parameter, "get_Type", services.Item);
        Set(services.AddMethod, "get_IsStatic", false);
        Set(services.AddMethod, "get_Parameters", ImmutableArray.Create(parameter));
        Set(target, "GetMembers", ImmutableArray.Create<Symbol>(services.AddMethod));
        var ctor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(ctor, "get_IsStatic", false);
        Set(ctor, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(target, "get_Constructors", ImmutableArray.Create(ctor));

        var result = Bind(services, "first, second", target);
        if (useBuilder)
            Assert.Same(services.BuilderResult, result);
        else
        {
            var collection = Assert.IsType<BoundCollectionExpression>(result);
            Assert.Same(services.AddMethod, collection.CollectionSymbol);
            Assert.All(collection.Elements, item => Assert.Same(services.Item, item.Type));
        }
    }

    [Fact]
    public void RangeElementUsesIterationBindingAndStaticLength()
    {
        var services = new Services();
        var result = Assert.IsType<BoundCollectionExpression>(Bind(services, "1..=4", null, array: true));
        Assert.Equal(4, Assert.IsAssignableFrom<ArrayTypeSymbol>(result.Type).FixedLength);
        Assert.IsType<BoundSpreadElement>(Assert.Single(result.Elements));
        Assert.Equal(["range", "cache"], services.Events);
    }

    [Theory]
    [InlineData("a, b", 4, 2)]
    [InlineData("a, ...more", 2, 4)]
    public void FixedLengthReportsTargetBeforeActualCount(string source, int expected, int actual)
    {
        var services = new Services();
        services.Inputs.Enqueue(Vector(services.Item, 3));
        var target = Vector(services.Item, expected);
        var result = Bind(services, source, target);
        Assert.Same(target, result.Type);
        var diagnostic = Assert.Single(services.Diagnostics.AsEnumerable());
        Assert.Equal("RAV0133", diagnostic.Id);
        Assert.Equal($"Expected {expected} element(s) but found {actual}.", diagnostic.GetMessage());
    }

    [Fact]
    public void TypedSpreadValidatesItsItemAndRetainsItsSource()
    {
        var services = new Services();
        var input = Vector(services.Key, 2);
        services.Inputs.Enqueue(input);
        var target = Vector(services.Value, 3);
        var result = Assert.IsType<BoundCollectionExpression>(Bind(services, "a, ...more", target));
        Assert.Empty(services.Diagnostics.AsEnumerable());
        Assert.Same(services.Value, result.Elements.First().Type);
        Assert.Same(input, Assert.IsType<BoundSpreadElement>(result.Elements.Last()).Expression.Type);
        Assert.Equal([(services.Key, services.Value)], services.CheckedSpread);
    }

    [Fact]
    public void InferredArrayIncludesSpreadLength()
    {
        var services = new Services();
        services.Inputs.Enqueue(Vector(services.Item, 5));
        services.Inputs.Enqueue(services.Key);
        var result = Bind(services, "...more, last", null, array: true);
        var type = Assert.IsAssignableFrom<ArrayTypeSymbol>(result.Type);
        Assert.Equal(6, type.FixedLength);
        Assert.Same(services.Value, type.ElementType);
        Assert.Empty(services.CheckedSpread);
    }

    [Fact]
    public void NoExpectedTypeSelectsDefaultAfterMerging()
    {
        var services = new Services();
        services.Inputs.Enqueue(services.Item);
        services.Inputs.Enqueue(services.Key);
        var result = Bind(services, "a, b", null);
        Assert.Same(services.Provider, result.Type);
        Assert.Same(services.Value, services.DefaultItem);
    }

    [Fact]
    public void DictionarySyntaxDispatchesBeforeItemBinding()
    {
        var services = new Services();
        var target = services.CreateDictionary();
        Set(target, "get_IsUnion", false);
        var result = Assert.IsType<BoundDictionaryExpression>(Bind(services, "a: b", target));
        Assert.Same(target, result.Type);
        Assert.IsType<DictionaryEntryBinding>(Assert.Single(result.Elements));
    }

    [Fact]
    public void EmptyLiteralRequiresContextExceptWhenTargeted()
    {
        var services = new Services();
        Assert.IsType<BoundErrorExpression>(Bind(services, "", null));
        Assert.Equal("RAV2024", Assert.Single(services.Diagnostics.AsEnumerable()).Id);
        var target = Vector(services.Item, null);
        Assert.Same(target, Assert.IsType<BoundEmptyCollectionExpression>(Bind(services, "", target)).Type);
    }

    [Fact]
    public void UnionSelectionDeduplicatesAliasesAndRejectsTwoDistinctCandidates()
    {
        var services = new Services();
        var vector = Vector(services.Item, null);
        var alias = Named("A", "Example.Alias");
        Set(alias, "get_IsAlias", true);
        Set(alias, "get_UnderlyingSymbol", vector);
        var matrix = Vector(services.Item, null);
        Set(matrix, "get_Rank", 2);
        Assert.Same(vector, CollectionExpressionBinding.UniqueTarget(services, [matrix, alias, vector], false));
        var builder = services.Provider;
        Assert.Null(CollectionExpressionBinding.UniqueTarget(services, [vector, builder], false));
    }

    private static ArrayTypeSymbol Vector(TypeSymbol item, int? length)
    {
        var type = Make<ArrayTypeSymbol>(SymbolKind.Type, "Values", TypeKind.Array);
        Set(type, "get_Rank", 1);
        Set(type, "get_ElementType", item);
        Set(type, "get_FixedLength", length);
        return type;
    }

    private static BoundExpression Bind(Services services, string source, TypeSymbol? target, bool array = false)
    {
        var syntax = SyntaxTree.ParseText($"let result = [{source}]").GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();
        return CollectionExpressionBinding.Bind(services, services.Diagnostics, syntax, syntax.Elements, target, array);
    }

    private sealed class Services : ComprehensionBindingTests.Services, CollectionExpressionServices
    {
        public bool UseBuilder { get; init; }
        public BoundExpression? BuilderResult { get; private set; }

        public DiagnosticBag Diagnostics { get; } = new();
        public TypeSymbol? DefaultItem { get; private set; }

        public TypeSymbol? SpanItem(TypeSymbol? target) => null;
        public bool HasBuilder(NamedTypeSymbol target) => ReferenceEquals(target, Provider);
        public bool AcceptsArray(NamedTypeSymbol target) => false;
        public MethodSymbol? LookupAdd(NamedTypeSymbol target) => AddMethod;
        public BoundExpression ConvertUnion(BoundExpression expression, TypeSymbol target, SyntaxNode syntax) => expression;
        public BoundExpression? Build(SyntaxNode syntax, TypeSymbol target, IReadOnlyList<BoundExpression> elements, IReadOnlyList<SyntaxNode> nodes)
        {
            if (!UseBuilder)
                return null;
            Assert.Equal(elements.Count, nodes.Count);
            return BuilderResult = new BoundTypeExpression(target);
        }


        public BoundExpression? BindEnumerable(SyntaxNode syntax, NamedTypeSymbol target, IReadOnlyList<BoundExpression> elements, IReadOnlyList<SyntaxNode> nodes) => null;
        public BoundExpression ConvertItem(BoundExpression item, TypeSymbol target, SyntaxNode node, SyntaxNode? diagnosticSite) => item;
        public void ValidateSpread(TypeSymbol source, TypeSymbol target, SyntaxNode syntax) => CheckedSpread.Add((source, target));
        public int? KnownLength(IReadOnlyList<BoundExpression> elements, SyntaxNode syntax) => (int?)CollectionLength.Measure(this, elements);
        public override TypeSymbol ArrayType(TypeSymbol element) => Vector(element, null);
        public TypeSymbol InferredArray(TypeSymbol element, int? length) => Vector(element, length);

        public BoundExpression DefaultCollection(SyntaxNode syntax, TypeSymbol element, ImmutableArray<BoundExpression> elements)
        {
            DefaultItem = element;
            return new BoundCollectionExpression(Provider, elements);
        }

        public BoundExpression InvalidCollection(SyntaxNode syntax, TypeSymbol? invalidArray) => new BoundErrorExpression(ErrorType);
    }
}
