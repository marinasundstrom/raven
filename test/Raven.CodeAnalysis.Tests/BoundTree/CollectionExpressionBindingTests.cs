using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class CollectionExpressionBindingTests
{
    [Theory]
    [InlineData("")]
    [InlineData("key: value")]
    [InlineData("key: value, ...other: next")]
    public void RuntimeMapCanBindEmptyAndNamedEntries(string entries)
    {
        var services = new Services { UseMap = true };
        Set(services.Provider, "get_IsUnion", false);
        var block = Assert.IsType<BoundBlockExpression>(Bind(services, entries, services.Provider));
        Assert.Same(services.Provider, block.Type);
        Assert.Same(services.Provider, services.ConversionTarget);
        Assert.Empty(services.Diagnostics.AsEnumerable());

        var parts = entries.Split([',', ':'], StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries)
            .Select(name => name.TrimStart('.')).ToArray();
        Assert.Equal(parts.SelectMany(name => new[] { "bind " + name, "convert " + name }), services.Events);
        var map = Assert.IsType<BoundObjectCreationExpression>(Assert.IsType<BoundExpressionStatement>(block.Statements.Last()).Expression);
        Assert.Same(services.MapConstructor, map.Constructor);
        var list = Assert.IsType<BoundLocalAccess>(map.Arguments.First());
        Assert.Same(services.Ordinal, Assert.IsType<BoundPropertyAccess>(map.Arguments.Last()).Property);

        var calls = block.Statements.OfType<BoundExpressionStatement>().Select(s => s.Expression).OfType<BoundInvocationExpression>().ToArray();
        Assert.Equal(parts.Length / 2, calls.Length);
        Assert.Same(services.Captures[0], list.Local);
        Assert.Equal(1 + parts.Length, services.Captures.Count);
        for (var i = 0; i < calls.Length; i++)
        {
            Assert.Same(list, calls[i].Receiver);
            var pair = Assert.IsType<BoundObjectCreationExpression>(Assert.Single(calls[i].Arguments));
            Assert.Same(services.PairConstructor, pair.Constructor);
            Assert.Same(services.Captures[1 + 2 * i], Assert.IsType<BoundLocalAccess>(pair.Arguments.First()).Local);
            Assert.Same(services.Captures[2 + 2 * i], Assert.IsType<BoundLocalAccess>(pair.Arguments.Last()).Local);
        }
    }

    [Fact]
    public void RuntimeMapRejectsWholeSpreadsBeforeBindingLaterEntries()
    {
        var services = new Services { UseMap = true };
        Set(services.Provider, "get_IsUnion", false);
        Assert.IsType<BoundErrorExpression>(Bind(services, "...items, key: value", services.Provider));
        Assert.Equal(["invalid ...items"], services.Events);
        Assert.Null(services.ConversionTarget);
    }

    [Theory]
    [InlineData(0, false)]
    [InlineData(1, false)]
    [InlineData(2, false)]
    [InlineData(2, true)]
    public void SpanFactoryReceivesOneArgumentContainingEveryItem(int count, bool spread)
    {
        var services = new Services();
        var factory = services.CreateFactory(services.Span, services.Provider);
        var syntax = SyntaxTree.ParseText("let items = [a, b]").GetRoot();
        var values = Enumerable.Range(0, count).Select(_ => (BoundExpression)new BoundTypeExpression(services.Item)).ToArray();
        if (spread)
            values[0] = new BoundSpreadElement(new BoundTypeExpression(Vector(services.Item, 2)));

        var result = CollectionBuilderBinding.Bind(services, syntax, services.Provider, [factory],
            values, Enumerable.Repeat<SyntaxNode>(syntax, count).ToArray());
        var span = Assert.IsType<BoundCollectionExpression>(result);
        Assert.Same(services.Span, span.Type);
        Assert.Equal(values, span.Elements);
        Assert.Equal(spread ? 1 : 2, services.Resolutions);
        Assert.Equal(spread ? 1 : 0, services.CheckedSpread.Count);
        Assert.Same(factory, services.Invoked);
    }

    [Fact]
    public void FactorySpecializationUsesAvailableTypeWhenOriginalDefinitionIsMissing()
    {
        var services = new Services();
        var factory = services.CreateFactory(services.Span, services.Provider);
        Set(factory, "get_TypeParameters", ImmutableArray.Create(Parameter("T", 0)));
        Set(services.Provider, "get_OriginalDefinition", null);
        var syntax = SyntaxTree.ParseText("let items = []").GetRoot();
        var result = CollectionBuilderBinding.Bind(services, syntax, services.Provider, [factory], [], []);
        Assert.IsType<BoundCollectionExpression>(result);
        Assert.Same(services.Item, Assert.Single(services.ConstructedWith));
    }

    [Fact]
    public void SpreadRequiresFactoryReturningTarget()
    {
        var services = new Services();
        var factory = services.CreateFactory(services.Span, services.Item);
        var syntax = SyntaxTree.ParseText("let items = [...values]").GetRoot();
        var spread = new BoundSpreadElement(new BoundTypeExpression(Vector(services.Item, 2)));
        Assert.Null(CollectionBuilderBinding.Bind(services, syntax, services.Provider, [factory], [spread], [syntax]));
        Assert.Equal(0, services.Resolutions);
    }

    [Fact]
    public void FallbackPrefersIdentityAndPreservesOrderForTies()
    {
        var services = new Services();
        var converted = services.CreateFactory(services.Key, services.Provider);
        var exact = services.CreateFactory(services.Item, services.Provider);
        var equal = services.CreateFactory(services.Item, services.Provider);
        var argument = new BoundArgument(new BoundTypeExpression(services.Item), RefKind.None, null);
        Assert.Same(exact, CollectionBuilderBinding.Fallback(services, [converted, exact, equal], [argument], services.Provider));
        Assert.Null(CollectionBuilderBinding.Fallback(services, [exact], [], services.Provider));
    }

    [Fact]
    public void ExpandedParamsUsesEachArgumentAndRejectsAnIncompatibleItem()
    {
        var services = new Services();
        var factory = services.CreateFactory(Vector(services.Item, null), services.Provider, collector: true);
        var first = new BoundArgument(new BoundTypeExpression(services.Item), RefKind.None, null);
        var invalid = new BoundArgument(new BoundTypeExpression(services.Value), RefKind.None, null);
        Assert.Same(factory, CollectionBuilderBinding.Fallback(services, [factory], [first, first], services.Provider));
        Assert.Null(CollectionBuilderBinding.Fallback(services, [factory], [first, invalid], services.Provider));
    }

    [Theory]
    [InlineData(true, false, false)]
    [InlineData(false, false, false)]
    [InlineData(true, true, false)]
    [InlineData(false, true, false)]
    [InlineData(true, true, true)]
    public void BuilderTakesPriorityOverConstructibleAddTarget(bool useBuilder, bool union, bool empty)
    {
        var services = new Services { UseBuilder = useBuilder };
        var target = services.Provider;
        Set(target, "get_IsUnion", false);
        TypeSymbol expected = target;
        if (union)
        {
            var alias = Named("A", "Example.Alias");
            Set(alias, "get_IsAlias", true);
            Set(alias, "get_UnderlyingSymbol", target);
            var carrier = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Struct);
            Set(carrier, "get_IsUnion", true);
            Set(carrier, "get_MemberTypes", ImmutableArray.Create<TypeSymbol>(target, alias));
            expected = carrier;
        }

        var result = Bind(services, empty ? "" : "first, second", expected);
        Assert.Equal(1, services.BuilderLookups);
        Assert.Equal(empty ? 0 : 1, services.AddLookups);
        if (useBuilder)
        {
            Assert.Same(services.FactoryMethod, services.Invoked);
            Assert.Same(services.BuilderResult, result);
        }
        else
        {
            var collection = Assert.IsType<BoundCollectionExpression>(result);
            Assert.Same(services.AddMethod, collection.CollectionSymbol);
            Assert.All(collection.Elements, item => Assert.Same(services.Item, item.Type));
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void EnumerableTargetUsesTheClassifiedArrayOnce(bool union)
    {
        var services = new Services { HasAdd = false, ArrayConversion = new Conversion(isImplicit: true, isReference: true) };
        var target = services.EnumerableTarget();
        TypeSymbol expected = target;
        if (union)
        {
            var carrier = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Struct);
            Set(carrier, "get_IsUnion", true);
            Set(carrier, "get_MemberTypes", ImmutableArray.Create<TypeSymbol>(target, target));
            expected = carrier;
        }

        services.Inputs.Enqueue(services.Item);
        services.Inputs.Enqueue(Vector(services.Key, 2));
        var result = Bind(services, "first, ...more", expected);
        Assert.Same(target, result.Type);
        Assert.Equal(1, services.Classifications);
        Assert.Equal(1, services.AddLookups);
        Assert.Equal([(services.Key, services.Item)], services.CheckedSpread);
        Assert.Empty(services.Diagnostics.AsEnumerable());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void UnionRejectsMissingAndExplicitArrayConversions(bool exists)
    {
        var services = new Services { HasAdd = false, ArrayConversion = exists ? new Conversion(isImplicit: false, isReference: true) : Conversion.None };
        Assert.Null(CollectionExpressionBinding.UniqueTarget(services, [services.EnumerableTarget()], false));
        Assert.Equal(1, services.Classifications);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, true)]
    public void UnionRequiresAConstructibleItemTarget(bool accessible, bool abstractType)
    {
        var services = new Services { Accessible = accessible };
        Set(services.Provider, "get_IsAbstract", abstractType);
        Set(services.Provider, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Assert.Null(CollectionExpressionBinding.UniqueTarget(services, [services.Provider], false));
        Assert.Equal(0, services.AddLookups);
    }

    [Fact]
    public void InaccessibleFactoryDoesNotParticipateInOverloadResolution()
    {
        var services = new Services { UseBuilder = true, Accessible = false };
        Set(services.Provider, "get_IsUnion", false);
        Assert.IsType<BoundEmptyCollectionExpression>(Bind(services, "", services.Provider));
        Assert.Equal(0, services.Resolutions);
        Assert.Null(services.Invoked);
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
        Assert.Same(services.Value, Assert.Single(Assert.Single(services.Constructions)));
        Assert.Equal(["Provider"], services.Lookups);
        Assert.Same(services.Provider, services.ConversionTarget);
        Assert.Same(services.AddMethod, Assert.IsType<BoundCollectionExpression>(result).CollectionSymbol);
        Assert.Equal(1, services.AddLookups);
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
        var services = new Services { UseBuilder = true };
        var vector = Vector(services.Item, null);
        var alias = Named("A", "Example.Alias");
        Set(alias, "get_IsAlias", true);
        Set(alias, "get_UnderlyingSymbol", vector);
        var matrix = Vector(services.Item, null);
        Set(matrix, "get_Rank", 2);
        Assert.Same(vector, CollectionExpressionBinding.UniqueTarget(services, [matrix, alias, vector], false)?.Type);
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

    private sealed class Services : ComprehensionBindingTests.Services, CollectionBuilderServices
    {
        public NamedTypeSymbol Span { get; } = Named("A", "System.ReadOnlySpan");
        public MethodSymbol? Invoked { get; private set; }
        public int Resolutions { get; private set; }

        public MethodSymbol CreateFactory(TypeSymbol input, TypeSymbol result, bool collector = false)
        {
            Set(Provider, "get_Arity", 1);
            Set(Provider, "get_TypeArguments", ImmutableArray.Create(Item));
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "values");
            Set(parameter, "get_Type", input);
            Set(parameter, "get_IsVarParams", collector);
            Set(parameter, "get_HasExplicitDefaultValue", false);
            var method = Make<MethodSymbol>(SymbolKind.Method, "Create");
            Set(method, "get_Parameters", ImmutableArray.Create(parameter));
            Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
            Set(method, "get_ReturnType", result);
            return method;
        }

        public ImmutableArray<TypeSymbol> ConstructedWith { get; private set; }

        public MethodSymbol ConstructFactory(MethodSymbol method, ImmutableArray<TypeSymbol> arguments)
        {
            ConstructedWith = arguments;
            return method;
        }
        public ImmutableArray<MethodSymbol> DistinctFactories(ImmutableArray<MethodSymbol> methods) => methods;

        public MethodSymbol? ResolveFactory(ImmutableArray<MethodSymbol> methods, BoundArgument[] arguments, SyntaxNode syntax)
        {
            Resolutions++;
            if (UseBuilder)
                return Assert.Single(methods);
            return arguments.Length == 1 && arguments[0].Expression is BoundCollectionExpression ? methods.Single() : null;
        }

        public MethodSymbol? InferFactory(MethodSymbol method, BoundArgument[] arguments) => method;
        public TypeSymbol? ParamsItem(TypeSymbol type) => (type as ArrayTypeSymbol)?.ElementType;

        public int? ArgumentCost(TypeSymbol source, TypeSymbol target)
            => ReferenceEquals(source, target) ? 0 : ReferenceEquals(target, Key) ? 1 : null;

        public int? ReturnCost(TypeSymbol source, TypeSymbol target) => ReferenceEquals(source, target) ? 0 : null;

        public BoundExpression? InvokeFactory(MethodSymbol method, BoundArgument[] arguments, NamedTypeSymbol target, SyntaxNode syntax)
        {
            Invoked = method;
            if (UseBuilder)
                return BuilderResult = new BoundTypeExpression(target);
            return Assert.Single(arguments).Expression;
        }

        public bool UseBuilder { get; init; }
        public BoundExpression? BuilderResult { get; private set; }

        public DiagnosticBag Diagnostics { get; } = new();

        public bool UseMap { get; init; }
        public MethodSymbol MapConstructor { get; } = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        public MethodSymbol PairConstructor { get; } = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        public PropertySymbol Ordinal { get; } = Make<PropertySymbol>(SymbolKind.Property, "Ordinal");
        public List<LocalSymbol> Captures { get; } = [];

        public MapLiteralBinding? ResolveMapLiteral(NamedTypeSymbol target)
        {
            if (!UseMap)
                return null;

            Set(target, "get_TypeArguments", ImmutableArray.Create(Key, Value));
            Set(MapConstructor, "get_ContainingType", target);
            Set(PairConstructor, "get_ContainingType", Item);
            Set(Ordinal, "get_Type", Item);
            var list = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
            Set(list, "get_ContainingType", Span);
            Set(Item, "get_IsValueType", true);
            Set(AddMethod, "get_ReturnType", Item);
            return new(PairConstructor, list, AddMethod, MapConstructor, Ordinal);
        }

        public LocalSymbol MapTemporary(string name, BoundExpression value, SyntaxNode syntax)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", value.Type);
            Captures.Add(local);
            return local;
        }

        public BoundExpression InvalidMapElement(CollectionElementSyntax element, NamedTypeSymbol target)
            => InvalidDictionary(element, "invalid " + element.ToString().Trim());

        public TypeSymbol? SpanItem(TypeSymbol? target) => ReferenceEquals(target, Span) ? Item : null;
        public int BuilderLookups { get; private set; }
        public MethodSymbol FactoryMethod { get; } = Make<MethodSymbol>(SymbolKind.Method, "Create");

        public CollectionFactory? FindBuilder(NamedTypeSymbol target)
        {
            BuilderLookups++;
            if (!UseBuilder || !ReferenceEquals(target, Provider))
                return null;

            Set(target, "get_Arity", 0);
            Set(FactoryMethod, "get_IsStatic", true);
            var instance = Make<MethodSymbol>(SymbolKind.Method, "Create");
            Set(instance, "get_IsStatic", false);
            var builder = Named("A", "Example.Builder");
            Set(builder, "GetMembers", ImmutableArray.Create<Symbol>(instance, FactoryMethod));
            return new CollectionFactory(builder, "Create");
        }

        public Conversion ArrayConversion { get; init; }
        public int Classifications { get; private set; }
        private TypeSymbol? _classifiedArray;

        public NamedTypeSymbol EnumerableTarget()
        {
            Set(Provider, "get_IsUnion", false);
            Set(Provider, "GetMembers", ImmutableArray<Symbol>.Empty);
            Set(Provider, "get_SpecialType", SpecialType.System_Collections_Generic_IEnumerable_T);
            Set(Provider, "get_TypeArguments", ImmutableArray.Create(Item));
            return Provider;
        }

        public Conversion ClassifyArray(TypeSymbol array, NamedTypeSymbol target)
        {
            Assert.Same(Provider, target);
            Assert.Same(Item, Assert.IsAssignableFrom<ArrayTypeSymbol>(array).ElementType);
            Classifications++;
            _classifiedArray = array;
            return ArrayConversion;
        }

        public BoundExpression ConvertUnion(BoundExpression expression, TypeSymbol target, SyntaxNode syntax) => expression;

        public BoundExpression ApplyArray(BoundCollectionExpression array, NamedTypeSymbol target, Conversion conversion, SyntaxNode syntax)
        {
            Assert.Same(_classifiedArray, array.Type);
            Assert.Equal(ArrayConversion, conversion);
            Assert.Collection(array.Elements, first => Assert.Same(Item, first.Type), spread => Assert.IsType<BoundSpreadElement>(spread));
            return new BoundTypeExpression(target);
        }

        public BoundExpression ConvertItem(BoundExpression item, TypeSymbol target, SyntaxNode node, SyntaxNode? diagnosticSite) => item;
        public void ValidateSpread(TypeSymbol source, TypeSymbol target, SyntaxNode syntax) => CheckedSpread.Add((source, target));
        public int? KnownLength(IReadOnlyList<BoundExpression> elements, SyntaxNode syntax) => (int?)CollectionLength.Measure(this, elements);
        public override TypeSymbol ArrayType(TypeSymbol element) => Vector(element, null);
        public TypeSymbol InferredArray(TypeSymbol element, int? length) => Vector(element, length);

        public BoundExpression InvalidCollection(SyntaxNode syntax, TypeSymbol? invalidArray) => new BoundErrorExpression(ErrorType);
    }
}
