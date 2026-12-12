using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ExtensionReceiverInferenceTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RejectedInterfaceDoesNotBindTheNextCandidate(bool includeUserDefined)
    {
        var definition = Type("Pair");
        var variable = Parameter("T", 0);
        var wanted = Type("Wanted");
        var wrong = Type("Wrong");
        var right = Type("Right");
        var receiver = Type("Receiver");
        Set(receiver, "get_AllInterfaces", ImmutableArray.Create(
            Apply(definition, wrong, wrong), Apply(definition, right, wanted)));
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>();
        var inference = new ExtensionReceiverInference(new Services(), includeUserDefined);
        Assert.True(inference.TryUnify(Apply(definition, variable, wanted), receiver, map));
        Assert.Same(right, map[variable]);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FailedMatchRestoresWidenedBindingsAndRemovesNewOnes(bool includeUserDefined)
    {
        var definition = Type("Triple");
        var first = Parameter("T", 0);
        var second = Parameter("U", 1);
        var original = Type("Derived");
        var wider = Type("Base");
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol> { [first] = original };
        var services = new Services(original, wider);
        var inference = new ExtensionReceiverInference(services, includeUserDefined);
        Assert.False(inference.TryUnify(Apply(definition, first, second, Type("Required")),
            Apply(definition, wider, original, Type("Other")), map));
        Assert.Same(original, Assert.Single(map).Value);
        Assert.Equal(new[] { includeUserDefined, includeUserDefined }, services.Policies);
        Assert.True(inference.TryUnify(first, wider, map));
        Assert.Same(wider, map[first]);
    }

    [Fact]
    public void BaseTypeIsConsideredAfterAnUnsuccessfulInterface()
    {
        var definition = Type("Pair");
        var variable = Parameter("T", 0);
        var wanted = Type("Wanted");
        var value = Type("Value");
        var receiver = Type("Receiver");
        Set(receiver, "get_AllInterfaces", ImmutableArray.Create(Apply(definition, Type("Other"), value)));
        Set(receiver, "get_BaseType", Apply(definition, value, wanted));
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>();
        Assert.True(new ExtensionReceiverInference(new Services(), true).TryUnify(
            Apply(definition, variable, wanted), receiver, map));
        Assert.Same(value, map[variable]);
    }

    [Theory]
    [InlineData(1, 1, true)]
    [InlineData(1, 2, false)]
    [InlineData(2, 1, false)]
    [InlineData(2, 2, true)]
    public void ArrayRankMustAgreeBeforeBindingElements(int expected, int actual, bool success)
    {
        var variable = Parameter("T", 0);
        var value = Type("Value");
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>();
        Assert.Equal(success, new ExtensionReceiverInference(new Services(), true).TryUnify(
            ArrayOf(variable, expected), ArrayOf(value, actual), map));
        if (success)
            Assert.Same(value, map[variable]);
        else
            Assert.Empty(map);
    }

    [Theory]
    [InlineData(1, true, true)]
    [InlineData(2, true, false)]
    [InlineData(1, false, false)]
    public void CollectionShortcutNeedsAVectorAndOneTypeArgument(int rank, bool hasElement, bool success)
    {
        var variable = Parameter("T", 0);
        var definition = Type("IEnumerable");
        Set(definition, "get_SpecialType", SpecialType.System_Collections_Generic_IEnumerable_T);
        var collection = hasElement ? Apply(definition, variable) : definition;
        var value = Type("Value");
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>();
        Assert.Equal(success, new ExtensionReceiverInference(new Services(), true).TryUnify(
            collection, ArrayOf(value, rank), map));
        if (success)
            Assert.Same(value, map[variable]);
        else
            Assert.Empty(map);
    }

    [Theory]
    [InlineData(true, false, true)]
    [InlineData(false, false, true)]
    [InlineData(false, true, false)]
    public void NullableParameterInfersFromNullableOrReferenceArgument(bool nullable, bool valueType, bool success)
    {
        var variable = Parameter("T", 0);
        var value = Type("Value");
        Set(value, "get_IsValueType", valueType);
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>();
        Assert.Equal(success, new ExtensionReceiverInference(new Services(), true).TryUnify(
            Wrap(variable), nullable ? Wrap(value) : value, map));
        if (success)
            Assert.Same(value, map[variable]);
        else
            Assert.Empty(map);

        static TypeSymbol Wrap(TypeSymbol underlying)
        {
            var wrapper = Make<TypeSymbol>(SymbolKind.Type, "Nullable", TypeKind.Nullable);
            Set(wrapper, "get_IsNullable", true);
            Set(wrapper, "get_UnderlyingSymbol", underlying);
            return wrapper;
        }
    }

    [Fact]
    public void LiteralContributesItsUnderlyingType()
    {
        var variable = Parameter("T", 0);
        var value = Type("Value");
        var literal = new LiteralTypeSymbol(value, 42, Make<AssemblySymbol>(SymbolKind.Assembly, "Lib"));
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>();
        Assert.True(new ExtensionReceiverInference(new Services(), true).TryUnify(variable, literal, map));
        Assert.Same(value, map[variable]);
    }

    private static ArrayTypeSymbol ArrayOf(TypeSymbol element, int rank)
    {
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(array, "get_Rank", rank);
        Set(array, "get_ElementType", element);
        Set(array, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return array;
    }

    private static NamedTypeSymbol Apply(NamedTypeSymbol definition, params TypeSymbol[] arguments)
    {
        var type = Type(definition.Name);
        Set(type, "get_OriginalDefinition", definition);
        Set(type, "get_ConstructedFrom", definition);
        Set(type, "get_TypeArguments", arguments.ToImmutableArray());
        return type;
    }

    private static NamedTypeSymbol Type(string name)
    {
        var type = Named("Lib", name);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_IsNullable", false);
        Set(type, "get_Arity", 0);
        Set(type, "get_BaseType", null);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_IsUnboundGenericType", false);
        return type;
    }

    private sealed class Services(TypeSymbol? from = null, TypeSymbol? to = null) : TypeInferenceServices
    {
        public List<bool> Policies { get; } = [];

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Policies.Add(includeUserDefined);
            return ReferenceEquals(from, source) && ReferenceEquals(to, destination)
                ? new Conversion(isImplicit: true)
                : Conversion.None;
        }
    }
}
