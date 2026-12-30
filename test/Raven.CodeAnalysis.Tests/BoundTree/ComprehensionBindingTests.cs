using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ComprehensionBindingTests
{
    [Fact]
    public void TypedDictionaryBindsEachPairBeforeConvertingBothParts()
    {
        var services = new Services();
        var provider = services.CreateDictionary();
        var result = BindDictionaryLiteral(services, "a: b, ...c: d", provider);
        var dictionary = Assert.IsType<BoundDictionaryExpression>(result);
        Assert.Same(provider, dictionary.Type);
        Assert.Same(services.AddMethod, dictionary.CollectionSymbol);
        Assert.Equal(["bind a", "bind b", "convert a", "convert b", "bind c", "bind d", "convert c", "convert d"], services.Events);
        Assert.Equal(2, dictionary.Elements.Count());
        Assert.All(dictionary.Elements, element =>
        {
            var entry = Assert.IsType<DictionaryEntryBinding>(element);
            Assert.Same(services.Key, entry.Key.Type);
            Assert.Same(services.Value, entry.Value.Type);
        });
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DictionaryProviderAndExposedInterfaceRemainDistinct(bool inferred)
    {
        var services = new Services();
        var provider = services.CreateDictionary();
        var contract = services.Exposed;
        services.Inputs.Enqueue(services.Key);
        services.Inputs.Enqueue(services.Value);
        var result = BindDictionaryLiteral(services, "a: b", inferred ? null : contract);
        Assert.Same(provider, Assert.IsType<BoundDictionaryExpression>(result).Type);
        Assert.Same(contract, services.ConversionTarget);
        Assert.Equal(inferred, services.Inferred);
        Assert.Equal(inferred ? 0 : 2, services.Inputs.Count);
        if (inferred)
        {
            Assert.Equal(["Contract", "Provider"], services.Lookups);
            Assert.Equal(2, services.Constructions.Count);
            Assert.All(services.Constructions, arguments =>
            {
                Assert.Same(services.Key, arguments[0]);
                Assert.Same(services.Value, arguments[1]);
            });
            Assert.Equal(1, services.AddLookups);
        }
        else
        {
            Assert.Empty(services.Lookups);
        }
    }

    [Theory]
    [InlineData("Contract", 1)]
    [InlineData("Provider", 2)]
    public void MissingCollectionDefinitionStopsBeforeConstruction(string missing, int lookups)
    {
        var services = new Services { Missing = missing };
        var syntax = SyntaxTree.ParseText("let items = [a: b]").GetRoot();
        Assert.Null(CollectionDefaultBinding.Resolve(services, syntax, services.KeyedDefaults, [services.Key, services.Value]));
        Assert.Equal(lookups, services.Lookups.Count);
        Assert.Empty(services.Constructions);
        Assert.Equal(missing, Assert.Single(services.Events));
    }

    [Theory]
    [InlineData(true, false, true)]
    [InlineData(false, true, true)]
    [InlineData(true, true, false)]
    public void InvalidProviderDoesNotConstructTheExposedInterface(bool accessible, bool hasAdd, bool concrete)
    {
        var services = new Services { Accessible = accessible, HasAdd = hasAdd };
        Set(services.Provider, "get_IsAbstract", !concrete);
        var syntax = SyntaxTree.ParseText("let items = [a: b]").GetRoot();
        Assert.Null(CollectionDefaultBinding.Resolve(services, syntax, services.KeyedDefaults, [services.Key, services.Value]));
        Assert.Single(services.Constructions);
        Assert.Equal("Provider", Assert.Single(services.Events));
        Assert.Equal(accessible && concrete ? 1 : 0, services.AddLookups);
    }

    [Fact]
    public void DictionaryReceiverUsesInheritedReadonlyContract()
    {
        var services = new Services();
        var provider = services.CreateDictionary();
        Set(provider, "get_AllInterfaces", ImmutableArray.Create(services.Exposed));
        Assert.Same(services.Exposed, DictionaryExpressionBinding.Receiver(provider));
        Assert.True(DictionaryExpressionBinding.IsCandidate(provider));
    }

    [Theory]
    [InlineData("a: b, c", false, "collection element")]
    [InlineData("a: b", true, "array element")]
    public void DictionaryRejectsMixedAndArrayShapesBeforeBinding(string source, bool array, string destination)
    {
        var services = new Services();
        Assert.IsType<BoundErrorExpression>(BindDictionaryLiteral(services, source, null, array));
        Assert.Equal([destination], services.Events);
    }

    [Fact]
    public void TypedDictionarySpreadChecksKeyThenValueWithoutTargetTypingTheSource()
    {
        var services = new Services();
        var provider = services.CreateDictionary();
        var pair = Named("A", "System.Collections.Generic.KeyValuePair`2");
        Set(pair, "get_TypeArguments", ImmutableArray.Create(services.Item, services.Value));
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Pairs", TypeKind.Array);
        Set(array, "get_ElementType", pair);
        services.Inputs.Enqueue(array);
        var result = BindDictionaryLiteral(services, "a: b, ...pairs", provider);
        var spread = Assert.IsType<DictionarySpreadBinding>(Assert.IsType<BoundDictionaryExpression>(result).Elements.Last());
        Assert.Same(array, spread.Expression.Type);
        Assert.Equal([(services.Item, services.Key), (services.Value, services.Value)], services.CheckedSpread);
    }

    private static BoundExpression BindDictionaryLiteral(Services services, string source, TypeSymbol? target, bool array = false)
    {
        var syntax = SyntaxTree.ParseText($"let result = [{source}]").GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();
        return DictionaryExpressionBinding.Bind(services, new DiagnosticBag(), syntax, syntax.Elements, target, array);
    }

    [Fact]
    public void DictionaryInferenceBindsPairsInOrderAndMergesColumnsSeparately()
    {
        var services = new Services();
        services.Inputs.Enqueue(services.Item);
        services.Inputs.Enqueue(services.Item);
        services.Inputs.Enqueue(services.Key);
        services.Inputs.Enqueue(services.Key);
        var result = DictionaryElementInference.Infer(services, new DiagnosticBag(), Elements("a: b, ...c: d"));
        Assert.Equal(["a", "b", "c", "d"], services.Events);
        Assert.True(result.HasValue);
        Assert.Same(services.Value, result.Value.Key);
        Assert.Same(services.Value, result.Value.Value);
    }

    [Fact]
    public void DictionaryKeyConflictPrecedesValueConflict()
    {
        var services = new Services();
        services.Inputs.Enqueue(services.Key);
        services.Inputs.Enqueue(services.Value);
        services.Inputs.Enqueue(services.Item);
        services.Inputs.Enqueue(services.Key);
        var elements = Elements("a: b, c: d");
        Assert.Null(DictionaryElementInference.Infer(services, new DiagnosticBag(), elements));
        Assert.Same(services.Key, services.Conflict.Left);
        Assert.Same(services.Item, services.Conflict.Right);
        Assert.Equal(elements[0].Span, services.Conflict.Syntax!.Span);
    }

    [Fact]
    public void DictionaryComprehensionContributesBothSelectorTypes()
    {
        var services = new Services();
        var result = DictionaryElementInference.Infer(services, new DiagnosticBag(), Elements("for i in values => key: value"));
        Assert.True(result.HasValue);
        Assert.Same(services.Item, result.Value.Key);
        Assert.Same(services.Item, result.Value.Value);
    }

    [Fact]
    public void MissingDictionarySpreadTypeReportsSourceAndStopsBinding()
    {
        var services = new Services();
        services.Inputs.Enqueue(null);
        var diagnostics = new DiagnosticBag();
        var elements = Elements("...missing, key: value");
        Assert.Null(DictionaryElementInference.Infer(services, diagnostics, elements));
        Assert.Equal("RAV2022", Assert.Single(diagnostics.AsEnumerable()).Id);
        Assert.Equal(["missing"], services.Events);
    }

    [Theory]
    [InlineData(0, 2, false)]
    [InlineData(1, 1, false)]
    [InlineData(1, 2, true)]
    public void DictionarySpreadChecksImportedGenericArity(int enumerableArity, int pairArity, bool valid)
    {
        var services = new Services();
        var pair = Named("A", "System.Collections.Generic.KeyValuePair`2");
        Set(pair, "get_TypeArguments", ImmutableArray.Create(services.Key, services.Value).Take(pairArity).ToImmutableArray());
        var contract = Named("A", "System.Collections.Generic.IEnumerable`1");
        Set(contract, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(pair).Take(enumerableArity).ToImmutableArray());
        var container = Named("A", "Example.Container");
        Set(container, "get_AllInterfaces", ImmutableArray.Create(contract));
        var result = DictionaryElementInference.Spread(container);
        Assert.Equal(valid, result.HasValue);
        if (result is { } types)
        {
            Assert.Same(services.Key, types.Key);
            Assert.Same(services.Value, types.Value);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DictionarySpreadSelectsThePairContractAfterAnUnrelatedEnumerable(bool constrained)
    {
        var services = new Services();
        var pair = Named("A", "System.Collections.Generic.KeyValuePair`2");
        Set(pair, "get_OriginalDefinition", null);
        Set(pair, "get_TypeArguments", ImmutableArray.Create(services.Key, services.Value));
        ((IdentityProxy)pair).ReadOnce.Add("get_TypeArguments");
        var other = Named("A", "System.Collections.Generic.IEnumerable`1");
        Set(other, "get_TypeArguments", ImmutableArray.Create(services.Item));
        var contract = Named("A", "System.Collections.Generic.IEnumerable`1");
        Set(contract, "get_OriginalDefinition", null);
        Set(contract, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(pair));
        TypeSymbol source = constrained ? Parameter("TSource", 0) : Named("A", "Example.Container");
        Set(source, "get_AllInterfaces", ImmutableArray.Create(other, contract));
        ((IdentityProxy)source).ReadOnce.Add("get_AllInterfaces");

        var spread = DictionaryElementInference.Spread(source);

        Assert.Same(pair, spread?.Type);
        Assert.Same(services.Key, spread?.Key);
        Assert.Same(services.Value, spread?.Value);
    }

    private static SeparatedSyntaxList<CollectionElementSyntax> Elements(string source)
        => SyntaxTree.ParseText($"let result = [{source}]").GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single().Elements;

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SpreadInfersImplementedContractBeforeContainerArgument(bool useSpecialType)
    {
        var services = new Services();
        var contract = Named("A", "Example.IEnumerable`1");
        Set(contract, "get_TypeArguments", ImmutableArray.Create(services.Item));
        if (useSpecialType)
            Set(contract, "get_SpecialType", SpecialType.System_Collections_Generic_IEnumerable_T);
        else
        {
            var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
            Set(ns, "get_IsGlobalNamespace", true);
            foreach (var name in new[] { "System", "Collections", "Generic" })
            {
                var child = Make<NamespaceSymbol>(SymbolKind.Namespace, name);
                Set(child, "get_ContainingNamespace", ns);
                ns = child;
            }
            Set(contract, "get_ContainingNamespace", ns);
        }

        var container = Named("A", "Example.Container");
        Set(container, "get_TypeArguments", ImmutableArray.Create(services.Key));
        Set(container, "get_AllInterfaces", ImmutableArray.Create(contract));
        ((IdentityProxy)container).ReadOnce.Add("get_AllInterfaces");
        var spread = CollectionElementInference.Spread(services, container);
        Assert.True(spread.IsEnumerable);
        Assert.Same(services.Item, spread.Element);
    }

    [Fact]
    public void InferenceReportsFirstConflictAfterMergingArraySpread()
    {
        var services = new Services();
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Values", TypeKind.Array);
        Set(array, "get_ElementType", services.Item);
        var result = CollectionElementInference.Infer(services, [
            new BoundSpreadElement(new BoundTypeExpression(array)),
            new BoundTypeExpression(services.Key),
            new BoundTypeExpression(services.Item),
            new BoundTypeExpression(services.Key)
        ]);
        Assert.Same(services.Value, result.Element);
        Assert.Same(services.Item, result.Conflict);
    }

    [Fact]
    public void ErrorElementsDoNotSupplyACommonType()
    {
        var services = new Services();
        var error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        var result = CollectionElementInference.Infer(services, [new BoundErrorExpression(error)]);
        Assert.Same(services.ObjectType, result.Element);
        Assert.Null(result.Conflict);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NonGenericSpreadUsesObjectDespiteContainerTypeArgument(bool special)
    {
        var services = new Services();
        var contract = Named("A", "System.Collections.IEnumerable");
        if (special)
            Set(contract, "get_SpecialType", SpecialType.System_Collections_IEnumerable);
        else
        {
            var root = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
            Set(root, "get_IsGlobalNamespace", true);
            var system = Make<NamespaceSymbol>(SymbolKind.Namespace, "System");
            Set(system, "get_ContainingNamespace", root);
            var collections = Make<NamespaceSymbol>(SymbolKind.Namespace, "Collections");
            Set(collections, "get_ContainingNamespace", system);
            Set(contract, "get_ContainingNamespace", collections);
        }

        Set(services.Key, "get_TypeArguments", ImmutableArray.Create(services.Item));
        Set(services.Key, "get_AllInterfaces", ImmutableArray.Create(contract));
        ((IdentityProxy)services.Key).ReadOnce.Add("get_AllInterfaces");
        var spread = CollectionElementInference.Spread(services, services.Key);
        Assert.True(spread.IsEnumerable);
        Assert.Same(services.ObjectType, spread.Element);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void EnumerableConstraintTakesPrecedenceOverUntypedContract(bool typedFirst)
    {
        var services = new Services();
        var untyped = Named("A", "System.Collections.IEnumerable");
        Set(untyped, "get_SpecialType", SpecialType.System_Collections_IEnumerable);
        var typed = Named("A", "System.Collections.Generic.IEnumerable`1");
        Set(typed, "get_SpecialType", SpecialType.System_Collections_Generic_IEnumerable_T);
        Set(typed, "get_TypeArguments", ImmutableArray.Create(services.Item));
        var parameter = Parameter("TSource", 0);
        Set(parameter, "get_AllInterfaces", typedFirst ? ImmutableArray.Create(typed, untyped) : ImmutableArray.Create(untyped, typed));
        ((IdentityProxy)parameter).ReadOnce.Add("get_AllInterfaces");

        var spread = CollectionElementInference.Spread(services, parameter);
        Assert.True(spread.IsEnumerable);
        Assert.Same(services.Item, spread.Element);
    }

    [Fact]
    public void LookalikeEnumerableOutsideSystemCollectionsDoesNotSupplyAnElement()
    {
        var services = new Services();
        var other = Named("A", "Example.IEnumerable");
        Set(other, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Assert.False(CollectionElementInference.Spread(services, other).IsEnumerable);
    }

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
    public void RangeSpreadCachesSourceAndUsesTheIterationSlotAsSelector()
    {
        var services = new Services();
        var syntax = Parse<CollectionComprehensionElementSyntax>("for i in 1..=4 => i");
        var spread = ComprehensionSourceBinding.BindRangeElement(services, Assert.IsType<RangeExpressionSyntax>(syntax.Source));
        var body = Assert.IsType<BoundCollectionComprehensionExpression>(spread!.Expression);
        Assert.Same(body.Source, services.CachedRange);
        Assert.Same(body.IterationLocal, Assert.IsType<BoundLocalAccess>(body.Selector).Local);
        Assert.Same(services.Item, body.ElementType);
        Assert.Equal(["range", "cache"], services.Events);
    }

    [Theory]
    [InlineData("for i in 1..=4 => result", true)]
    [InlineData("for i in values => result", false)]
    public void CollectionSourceDeterminesIterationTypeIndependentlyOfSelector(string text, bool range)
    {
        var services = new Services();
        var syntax = Parse<CollectionComprehensionElementSyntax>(text);
        var bound = ComprehensionSourceBinding.BindCollection(services, new DiagnosticBag(), syntax, services.Value);
        var body = Assert.IsType<BoundCollectionComprehensionExpression>(Assert.IsType<BoundSpreadElement>(bound).Expression);
        Assert.Same(services.Item, body.IterationLocal.Type);
        Assert.Same(services.Value, body.ElementType);
        Assert.Equal<string>(range ? ["range", "cache", "register", "result"] : ["source", "register", "result"], services.Events);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DictionarySourceKeepsKeyAndValueTargetsSeparate(bool typed)
    {
        var services = new Services();
        var syntax = Parse<DictionaryComprehensionElementSyntax>("for i in values => key: value");
        var result = ComprehensionSourceBinding.BindDictionary(services, new DiagnosticBag(), syntax,
            typed ? services.Key : null, typed ? services.Value : null);
        Assert.Same(services.Item, result.IterationLocal.Type);
        Assert.Same(typed ? services.Key : services.Item, result.KeyType);
        Assert.Same(typed ? services.Value : services.Item, result.ValueType);
        Assert.Equal("source", services.Events[0]);
    }

    [Fact]
    public void MissingDictionaryEntryTypePreservesTheBoundFilterDuringRecovery()
    {
        var services = new Services { HasDictionaryEntryType = false };
        var syntax = Parse<DictionaryComprehensionElementSyntax>("for i in values if keep => key: value");
        var result = ComprehensionSourceBinding.BindDictionary(services, new DiagnosticBag(), syntax, null, null);
        Assert.NotNull(result.Condition);
        Assert.Same(services.Item, result.IterationLocal.Type);
        Assert.IsType<BoundErrorExpression>(result.Source);
        Assert.IsType<BoundErrorExpression>(result.KeySelector);
        Assert.IsType<BoundErrorExpression>(result.ValueSelector);
    }

    [Fact]
    public void InvalidSourceStopsBeforeBindingEitherSelector()
    {
        var services = new Services { InvalidSource = true };
        var syntax = Parse<DictionaryComprehensionElementSyntax>("for i in missing => key: value");
        var result = ComprehensionSourceBinding.BindDictionary(services, new DiagnosticBag(), syntax, null, null);
        Assert.IsType<BoundErrorExpression>(result.Source);
        Assert.Same(services.ErrorType, result.KeyType);
        Assert.Same(services.ErrorType, result.ValueType);
        Assert.Equal(["source"], services.Events);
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

    internal class Services : DictionaryExpressionServices, CollectionLengthServices
    {
        public NamedTypeSymbol Exposed { get; } = Named("A", "System.Collections.Generic.IReadOnlyDictionary`2");
        public NamedTypeSymbol Provider { get; } = Named("A", "Example.Provider");
        public MethodSymbol AddMethod { get; } = Make<MethodSymbol>(SymbolKind.Method, "Add");
        public NamedTypeSymbol? ConversionTarget { get; private set; }
        public bool Inferred { get; private set; }
        public List<(TypeSymbol Source, TypeSymbol Target)> CheckedSpread { get; } = [];

        public NamedTypeSymbol CreateDictionary()
        {
            Set(Exposed, "get_TypeKind", TypeKind.Interface);
            Set(Exposed, "get_TypeArguments", ImmutableArray.Create(Key, Value));
            var key = Make<ParameterSymbol>(SymbolKind.Parameter, "key");
            var value = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
            Set(key, "get_Type", Key);
            Set(value, "get_Type", Value);
            Set(AddMethod, "get_IsStatic", false);
            Set(AddMethod, "get_Parameters", ImmutableArray.Create(key, value));
            var ignored = Make<MethodSymbol>(SymbolKind.Method, "Add");
            Set(ignored, "get_IsStatic", true);
            Set(Provider, "GetMembers", ImmutableArray.Create<Symbol>(ignored, AddMethod));
            return Provider;
        }

        public (string Exposed, string Implementation) ItemDefaults => ("Provider", "Provider");
        public (string Exposed, string Implementation) KeyedDefaults => ("Contract", "Provider");
        public List<string> Lookups { get; } = [];
        public List<TypeSymbol[]> Constructions { get; } = [];
        public int AddLookups { get; private set; }
        public string? Missing { get; init; }
        public bool Accessible { get; init; } = true;
        public bool HasAdd { get; init; } = true;

        public Services()
        {
            var constructor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
            Set(constructor, "get_IsStatic", false);
            Set(constructor, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
            Set(Provider, "get_Constructors", ImmutableArray.Create(constructor));
            Set(Provider, "get_IsAbstract", false);
            var item = Make<ParameterSymbol>(SymbolKind.Parameter, "item");
            Set(item, "get_Type", Item);
            Set(AddMethod, "get_IsStatic", false);
            Set(AddMethod, "get_Parameters", ImmutableArray.Create(item));
            Set(Provider, "GetMembers", ImmutableArray.Create<Symbol>(AddMethod));
        }

        public NamedTypeSymbol? LookupProvider(string metadataName)
        {
            Lookups.Add(metadataName);
            if (metadataName == Missing)
                return null;
            var type = metadataName == "Provider" ? Provider : Exposed;
            Set(type, "Construct", (Func<object?[]?, object?>)(args =>
            {
                Constructions.Add(Assert.IsType<TypeSymbol[]>(Assert.Single(args!)));
                return type;
            }));
            return type;
        }

        public bool CanAccessProviderMember(MethodSymbol member) => Accessible;

        public bool UsesDictionaryFactory(NamedTypeSymbol target) => false;

        public IEnumerable<Symbol> LookupAddMembers(NamedTypeSymbol target)
        {
            Assert.Same(Provider, target);
            AddLookups++;
            return HasAdd ? target.GetMembers("Add") : [];
        }

        public void ReportInvalidProvider(SyntaxNode syntax, string destination) => Events.Add(destination);

        public NamedTypeSymbol? InterfaceProvider(TypeSymbol key, TypeSymbol value)
        {
            Assert.Same(Key, key);
            Assert.Same(Value, value);
            return Provider;
        }

        public BoundExpression ConvertCollection(BoundExpression expression, NamedTypeSymbol target, SyntaxNode syntax, bool inferred)
        {
            ConversionTarget = target;
            Inferred = inferred;
            return expression;
        }

        public BoundExpression InvalidDictionary(SyntaxNode syntax, string? destination)
        {
            Events.Add(destination ?? "error");
            return new BoundErrorExpression(ErrorType);
        }

        public BoundExpression BindPart(ExpressionSyntax syntax, TypeSymbol? target)
        {
            Events.Add("bind " + syntax.ToString().Trim());
            return new BoundTypeExpression(target ?? Assert.IsAssignableFrom<TypeSymbol>(Inputs.Dequeue()));
        }

        public BoundExpression ConvertPart(ExpressionSyntax syntax, BoundExpression expression, TypeSymbol target)
        {
            Events.Add("convert " + syntax.ToString().Trim());
            Assert.Same(target, expression.Type);
            return expression;
        }

        public void CheckSpread(ExpressionSyntax syntax, TypeSymbol source, TypeSymbol target)
            => CheckedSpread.Add((source, target));

        public TypeSymbol ErrorType { get; } = Named("A", "Example.Error");
        public bool HasDictionaryEntryType { get; init; } = true;
        public bool InvalidSource { get; init; }
        public BoundExpression? CachedRange { get; private set; }

        public ComprehensionSource BindRange(RangeExpressionSyntax syntax)
        {
            Events.Add("range");
            var source = Assert.IsType<BoundCollectionComprehensionExpression>(Range(this, 1, 4, false).Expression).Source;
            return new ComprehensionSource(source, Item);
        }

        public void CacheRange(RangeExpressionSyntax syntax, BoundExpression range)
        {
            Events.Add("cache");
            CachedRange = range;
        }

        public BoundExpression BindSource(ExpressionSyntax syntax)
        {
            Events.Add("source");
            if (InvalidSource)
                return new BoundErrorExpression(ErrorType);
            var source = Parameter("TSource", 0);
            var enumerable = Named("A", "System.Collections.Generic.IEnumerable`1");
            Set(enumerable, "get_SpecialType", SpecialType.System_Collections_Generic_IEnumerable_T);
            Set(enumerable, "get_TypeArguments", ImmutableArray.Create(Item));
            Set(source, "get_AllInterfaces", ImmutableArray.Create(enumerable));
            return new BoundTypeExpression(source);
        }

        public Queue<TypeSymbol?> Inputs { get; } = new();
        public (TypeSymbol? Left, TypeSymbol? Right, SyntaxNode? Syntax) Conflict { get; private set; }

        public TypeSymbol? BindElementType(ExpressionSyntax syntax)
        {
            Events.Add(syntax.ToString().Trim());
            return Inputs.Dequeue();
        }

        public void ReportConflict(TypeSymbol left, TypeSymbol right, SyntaxNode syntax)
            => Conflict = (left, right, syntax);

        public TypeSymbol ObjectType => Value;
        public TypeSymbol? CommonType(TypeSymbol left, TypeSymbol right) =>
            ReferenceEquals(left, Item) && ReferenceEquals(right, Key) ? Value : null;

        public virtual TypeSymbol ArrayType(TypeSymbol element) => element;

        public ComprehensionBody BindCollectionBody(CollectionComprehensionElementSyntax syntax, TypeSymbol item, TypeSymbol? target)
            => ComprehensionBinding.Bind(this, new DiagnosticBag(), syntax, syntax.BindingKeyword, syntax.Target,
                item, syntax.Condition, syntax.Selector, target, null, null);

        public ComprehensionBody BindDictionaryBody(DictionaryComprehensionElementSyntax syntax, TypeSymbol item,
            TypeSymbol? key, TypeSymbol? value)
            => ComprehensionBinding.Bind(this, new DiagnosticBag(), syntax, syntax.BindingKeyword, syntax.Target,
                item, syntax.Condition, syntax.KeySelector, key, syntax.ValueSelector, value);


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
