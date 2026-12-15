using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadInferenceTypesContractTests
{
    [Fact]
    public void NormalizationUnwrapsRecursivelyButByRefProjectionRemovesOneLayer()
    {
        var value = Type("Value");
        var reference = new RefTypeSymbol(value);
        var address = new AddressTypeSymbolImplementation(reference);
        Assert.Same(value, OverloadInferenceTypes.NormalizeType(address));
        Assert.Same(reference, OverloadInferenceTypes.GetByRefInferenceElementType(address));
        Assert.Same(value, OverloadInferenceTypes.GetByRefInferenceElementType(reference));
        Assert.Same(value, OverloadInferenceTypes.NormalizeType(value));
        var literal = new LiteralTypeSymbol(value, 42, Make<AssemblySymbol>(SymbolKind.Assembly, "A"));
        Assert.Same(value, OverloadInferenceTypes.NormalizeType(literal));
    }

    [Fact]
    public void TupleAndNullableShapesRecognizeNominalAndStructuralRepresentations()
    {
        var value = Type("Value");
        var tuple = new StructuralTupleTypeSymbol([("value", value)]);
        Assert.True(OverloadInferenceTypes.TryGetTupleInferenceElementTypes(tuple, out var elements));
        Assert.Same(value, Assert.Single(elements));
        var nominal = Generic(value, SpecialType.System_ValueTuple_T1);
        Assert.True(OverloadInferenceTypes.TryGetTupleInferenceElementTypes(nominal, out elements));
        Assert.Same(value, Assert.Single(elements));
        Assert.False(OverloadInferenceTypes.TryGetTupleInferenceElementTypes(value, out elements));
        Assert.True(elements.IsDefault);
        var nullable = new NullableTypeSymbol(value, null, null, null, []);
        Assert.True(OverloadInferenceTypes.TryGetNullableInferenceUnderlyingType(nullable, out var underlying));
        Assert.Same(value, underlying);
        Assert.True(OverloadInferenceTypes.TryGetNullableInferenceUnderlyingType(Generic(value, SpecialType.System_Nullable_T), out underlying));
        Assert.Same(value, underlying);
        Assert.False(OverloadInferenceTypes.TryGetNullableInferenceUnderlyingType(value, out underlying));
        Assert.Null(underlying);
    }

    [Fact]
    public void MissingSubstitutionsPreserveIdentityAndReportNull()
    {
        var parameter = Parameter("T", 0);
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>();
        Assert.Same(parameter, OverloadInferenceTypes.SubstituteType(parameter, map));
        Assert.Same(parameter, OverloadInferenceTypes.SubstituteConstraintType(parameter, map));
        Assert.False(OverloadInferenceTypes.TryGetInferredTypeArgument(parameter, map, out var missing));
        Assert.Null(missing);
        var value = Type("Value");
        map.Add(parameter, value);
        Assert.Same(value, OverloadInferenceTypes.SubstituteType(parameter, map));
        Assert.Same(value, OverloadInferenceTypes.SubstituteConstraintType(parameter, map));
        Assert.True(OverloadInferenceTypes.TryGetInferredTypeArgument(parameter, map, out var inferred));
        Assert.Same(value, inferred);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ArraysRetainRankAndFixedLengthDuringSubstitution(bool constraint)
    {
        var parameter = Parameter("T", 0);
        var value = Type("Value");
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol> { [parameter] = value };
        foreach (var rank in new[] { 1, 2 })
        {
            var array = new ArrayTypeSymbolImplementation(null, parameter, null, null, null, [], rank, 12);
            var replaced = Assert.IsAssignableFrom<ArrayTypeSymbol>(constraint
                ? OverloadInferenceTypes.SubstituteConstraintType(array, map)
                : OverloadInferenceTypes.SubstituteType(array, map));
            Assert.Same(value, replaced.ElementType);
            Assert.Equal(rank, replaced.Rank);
            Assert.Equal(array.FixedLength, replaced.FixedLength);
            Assert.Same(parameter, array.ElementType);
        }
    }

    [Fact]
    public void ConstraintReconstructionFailureKeepsOriginalButOrdinarySubstitutionPropagates()
    {
        var parameter = Parameter("T", 0);
        var value = Type("Value");
        var generic = Generic(parameter);
        Set(generic, "Construct", new Func<object?[]?, object?>(_ => throw new InvalidOperationException("Cannot construct")));
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol> { [parameter] = value };
        Assert.Same(generic, OverloadInferenceTypes.SubstituteConstraintType(generic, map));
        Assert.Throws<InvalidOperationException>(() => OverloadInferenceTypes.SubstituteType(generic, map));
        Set(generic, "Construct", value);
        Assert.Same(value, OverloadInferenceTypes.SubstituteConstraintType(generic, map));
        Assert.Same(value, OverloadInferenceTypes.SubstituteType(generic, map));
    }

    [Fact]
    public void ConstraintReconstructionPropagatesCancellation()
    {
        var parameter = Parameter("T", 0);
        var generic = Generic(parameter);
        Set(generic, "Construct", new Func<object?[]?, object?>(_ => throw new OperationCanceledException()));
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol> { [parameter] = Type("Value") };

        Assert.Throws<OperationCanceledException>(() => OverloadInferenceTypes.SubstituteConstraintType(generic, map));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SubstitutionReadsArgumentsOnceAndPreservesUnchangedSlots(bool constraint)
    {
        var parameter = Parameter("T", 0);
        var value = Type("Value");
        var other = Type("Other");
        var generic = Generic(parameter);
        Set(generic, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(other, parameter, other, parameter));
        Set(generic, "get_Arity", 4);
        ((IdentityProxy)generic).ReadOnce.Add("get_TypeArguments");
        Set(generic, "Construct", new Func<object?[]?, object?>(args =>
        {
            var arguments = Assert.IsType<TypeSymbol[]>(Assert.Single(args!));
            Assert.Equal(new TypeSymbol[] { other, value, other, value }, arguments);
            return value;
        }));
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol> { [parameter] = value };

        Assert.Same(value, constraint
            ? OverloadInferenceTypes.SubstituteConstraintType(generic, map)
            : OverloadInferenceTypes.SubstituteType(generic, map));
    }

    [Fact]
    public void CanonicalMethodParametersUseOrdinalWithoutChangingTypeOwnedParameters()
    {
        var canonical = Parameter("T", 0);
        var other = Parameter("U", 0);
        var method = Make<MethodSymbol>(SymbolKind.Method, "M");
        Set(method, "get_TypeParameters", ImmutableArray.Create(canonical));
        Assert.Same(other, OverloadInferenceTypes.GetCanonicalTypeParameter(other, method));
        Set(other, "get_ContainingSymbol", method);
        Assert.Same(canonical, OverloadInferenceTypes.GetCanonicalTypeParameter(other, method));
        Assert.Same(other, OverloadInferenceTypes.GetCanonicalTypeParameter(other, null));
        Set(other, "get_Ordinal", 1);
        Assert.Same(other, OverloadInferenceTypes.GetCanonicalTypeParameter(other, method));
    }

    [Fact]
    public void OwnerEquivalenceRecognizesOriginalMethodsAndRejectsMissingOwners()
    {
        var definition = Make<MethodSymbol>(SymbolKind.Method, "M");
        var constructed = Make<MethodSymbol>(SymbolKind.Method, "Constructed");
        Set(constructed, "get_OriginalDefinition", definition);
        Assert.True(OverloadInferenceTypes.HaveEquivalentTypeParameterOwners(definition, constructed));
        Assert.False(OverloadInferenceTypes.HaveEquivalentTypeParameterOwners(null, null));
        var first = Parameter("T", 0);
        var second = Parameter("U", 0);
        Set(first, "get_ContainingSymbol", definition);
        Set(second, "get_ContainingSymbol", constructed);
        Assert.True(OverloadInferenceTypes.AreEquivalentTypeParameters(first, second));
        Set(second, "get_Ordinal", 1);
        Assert.False(OverloadInferenceTypes.AreEquivalentTypeParameters(first, second));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CallableSubstitutionUsesTheReconstructionContract(bool constraint)
    {
        var parameter = Parameter("T", 0);
        var value = Type("Value");
        var function = Make<StructuralFunctionSubstitution>(SymbolKind.Type, "Function", TypeKind.Delegate);
        Set(function, "Substitute", new Func<object?[]?, object?>(arguments =>
            ((Func<TypeSymbol, TypeSymbol>)arguments![0]!)(parameter)));
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol> { [parameter] = value };
        Assert.Same(value, constraint
            ? OverloadInferenceTypes.SubstituteConstraintType(function, map)
            : OverloadInferenceTypes.SubstituteType(function, map));
    }

    [Fact]
    public void ConstraintTupleSubstitutionRetainsElementNames()
    {
        var parameter = Parameter("T", 0);
        var value = Type("Value");
        var tuple = new StructuralTupleTypeSymbol([("entry", parameter)]);
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol> { [parameter] = value };
        var replaced = Assert.IsAssignableFrom<TupleTypeSymbol>(OverloadInferenceTypes.SubstituteConstraintType(tuple, map));
        Assert.Equal("entry", Assert.Single(replaced.TupleElements).Name);
        Assert.Same(value, replaced.TupleElements[0].Type);
        Assert.Same(parameter, tuple.TupleElements[0].Type);
    }

    private static NamedTypeSymbol Generic(TypeSymbol argument, SpecialType specialType = SpecialType.None)
    {
        var type = Type("Generic");
        Set(type, "get_TypeArguments", ImmutableArray.Create(argument));
        Set(type, "get_SpecialType", specialType);
        Set(type, "get_Arity", 1);
        return type;
    }

    private static NamedTypeSymbol Type(string name)
    {
        var type = Named("A", name);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_BaseType", null);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsReferenceType", true);
        return type;
    }
}
