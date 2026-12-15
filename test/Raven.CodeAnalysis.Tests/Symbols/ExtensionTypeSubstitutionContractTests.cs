using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Extensions = Raven.CodeAnalysis.SymbolExtensions;

namespace Raven.CodeAnalysis.Tests.Symbols;

public sealed class ExtensionTypeSubstitutionContractTests
{
    [Fact, Trait("Target", "Shared")]
    public void ParameterMappingAndUnchangedIdentityArePreserved()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        Assert.Same(parameter, Extensions.SubstituteTypeParameters(parameter, []));
        Assert.Same(value, Extensions.SubstituteTypeParameters(parameter, Map(parameter, value)));
        Assert.Same(value, Extensions.SubstituteTypeParameters(value, Map(parameter, value)));
    }

    [Fact, Trait("Target", "Shared")]
    public void ArraysRetainRankFixedLengthAndOwnership()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var owner = Type("Owner");
        foreach (var rank in new[] { 1, 2 })
        {
            var array = new ArrayTypeSymbolImplementation(null, parameter, owner, owner, null, [], rank, rank == 1 ? 8 : null);
            Assert.Same(array, Extensions.SubstituteTypeParameters(array, []));
            var changed = Assert.IsAssignableFrom<ArrayTypeSymbol>(Extensions.SubstituteTypeParameters(array, Map(parameter, value)));
            Assert.Same(value, changed.ElementType);
            Assert.Equal(rank, changed.Rank);
            Assert.Equal(array.FixedLength, changed.FixedLength);
            Assert.Same(owner, changed.ContainingSymbol);
            Assert.Same(parameter, array.ElementType);
        }
    }

    [Fact, Trait("Target", "Shared")]
    public void IndirectionsSubstituteElementsAndRetainUnchangedIdentity()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var map = Map(parameter, value);
        TypeSymbol[] shapes = [new RefTypeSymbol(parameter), new AddressTypeSymbolImplementation(parameter), new PointerTypeSymbolImplementation(parameter)];
        foreach (var shape in shapes)
            Assert.Same(shape, Extensions.SubstituteTypeParameters(shape, []));
        Assert.Same(value, Assert.IsType<RefTypeSymbol>(Extensions.SubstituteTypeParameters(shapes[0], map)).ElementType);
        Assert.Same(value, Assert.IsAssignableFrom<AddressTypeSymbol>(Extensions.SubstituteTypeParameters(shapes[1], map)).ReferencedType);
        Assert.Same(value, Assert.IsAssignableFrom<PointerTypeSymbol>(Extensions.SubstituteTypeParameters(shapes[2], map)).PointedAtType);
    }

    [Fact, Trait("Target", "Shared")]
    public void NullableSubstitutionRetainsAbiProjection()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var nullable = new NullableTypeSymbol(parameter, null, null, null, [], NullableAbiProjection.NullableValueType);
        Assert.Same(nullable, Extensions.SubstituteTypeParameters(nullable, []));
        var changed = Assert.IsType<NullableTypeSymbol>(Extensions.SubstituteTypeParameters(nullable, Map(parameter, value)));
        Assert.Same(value, changed.UnderlyingType);
        Assert.Equal(nullable.AbiProjection, changed.AbiProjection);
    }

    [Fact, Trait("Target", "Shared")]
    public void UnionAlternativesAreSubstitutedAndNormalized()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var union = StructuralUnionTypeSymbolImplementation.Create([parameter, value]);
        Assert.Same(union, Extensions.SubstituteTypeParameters(union, []));
        Assert.Same(value, Extensions.SubstituteTypeParameters(union, Map(parameter, value)));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void InferenceSubstitutesUnionsInsideArrayTypes(bool constraint)
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var union = StructuralUnionTypeSymbolImplementation.Create([parameter, value]);
        var array = new ArrayTypeSymbolImplementation(null, union, null, null, null, [], 1, 4);
        var map = Map(parameter, value);
        var result = Assert.IsAssignableFrom<ArrayTypeSymbol>(constraint
            ? OverloadInferenceTypes.SubstituteConstraintType(array, map)
            : OverloadInferenceTypes.SubstituteType(array, map));
        Assert.Same(value, result.ElementType);
        Assert.Equal(4, result.FixedLength);
        Assert.Same(union, array.ElementType);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoClrInferenceSubstitutesAndNormalizesIntersectionBounds(bool constraint)
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var generic = Generic(parameter, value);
        Set(generic, "get_Arity", 1);
        var intersection = IntersectionTypeSymbolImplementation.Create([generic, value]);
        var map = Map(parameter, value);
        Assert.Same(value, constraint
            ? OverloadInferenceTypes.SubstituteConstraintType(intersection, map)
            : OverloadInferenceTypes.SubstituteType(intersection, map));
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void IntersectionBoundsAreSubstitutedAndNormalized()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var intersection = IntersectionTypeSymbolImplementation.Create([Generic(parameter, value), value]);
        Assert.Same(intersection, Extensions.SubstituteTypeParameters(intersection, []));
        Assert.Same(value, Extensions.SubstituteTypeParameters(intersection, Map(parameter, value)));
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void StructuralTupleSubstitutionRetainsNames()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var tuple = new StructuralTupleTypeSymbol([("item", parameter)]);
        Assert.Same(tuple, Extensions.SubstituteTypeParameters(tuple, []));
        var changed = Assert.IsAssignableFrom<TupleTypeSymbol>(Extensions.SubstituteTypeParameters(tuple, Map(parameter, value)));
        Assert.Equal("item", Assert.Single(changed.TupleElements).Name);
        Assert.Same(value, changed.TupleElements[0].Type);
        Assert.Same(parameter, tuple.TupleElements[0].Type);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void StructuralFunctionSubstitutionRetainsRefKinds()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var function = new StructuralFunctionTypeSymbol([parameter], [RefKind.Ref], parameter, Type("Object"));
        Assert.Same(function, Extensions.SubstituteTypeParameters(function, []));
        var changed = Assert.IsType<StructuralFunctionTypeSymbol>(Extensions.SubstituteTypeParameters(function, Map(parameter, value)));
        Assert.Same(value, changed.ParameterTypes[0]);
        Assert.Same(value, changed.ReturnType);
        Assert.Equal(RefKind.Ref, changed.ParameterRefKinds[0]);
        Assert.Same(parameter, function.ReturnType);
    }

    [Fact, Trait("Target", "Shared")]
    public void NamedTypeReconstructionUsesDefinitionAndMappedArguments()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        var generic = Generic(parameter, value);
        Assert.Same(generic, Extensions.SubstituteTypeParameters(generic, []));
        Assert.Same(value, Extensions.SubstituteTypeParameters(generic, Map(parameter, value)));
    }

    [Fact, Trait("Target", "Shared")]
    public void NullableReplacementIsNotWrappedTwice()
    {
        var parameter = GenericParameter();
        var original = new NullableTypeSymbol(parameter, null, null, null, [], NullableAbiProjection.AnnotatedUnderlyingType);
        var replacement = new NullableTypeSymbol(Type("Value"), null, null, null, []);
        Assert.Same(replacement, Extensions.SubstituteTypeParameters(original, Map(parameter, replacement)));
    }

    [Fact, Trait("Target", "DotNet")]
    public void NominalTupleSubstitutionRetainsStorageAndLogicalName()
    {
        var parameter = GenericParameter();
        var value = Type("Value");
        NamedTypeSymbol Storage(TypeSymbol element)
        {
            var storage = Type("Storage");
            Set(storage, "get_Arity", 1);
            Set(storage, "get_SpecialType", SpecialType.System_ValueTuple_T1);
            Set(storage, "get_TypeArguments", ImmutableArray.Create(element));
            Set(storage, "Construct", (Func<object?[]?, object?>)(args => Storage(((TypeSymbol[])args![0]!)[0])));
            var field = Make<FieldSymbol>(SymbolKind.Field, "Item1");
            Set(field, "get_IsStatic", false);
            Set(field, "get_Type", element);
            Set(storage, "GetMembers", ImmutableArray.Create<Symbol>(field));
            return storage;
        }
        var storage = Storage(parameter);
        var tuple = TupleStorageLayout.Project(storage, TupleStorageLayout.Describe(storage), [("value", parameter)])!;
        Assert.Same(tuple, Extensions.SubstituteTypeParameters(tuple, []));
        var changed = Assert.IsAssignableFrom<TupleTypeSymbol>(Extensions.SubstituteTypeParameters(tuple, Map(parameter, value)));
        Assert.Same(value, Assert.Single(changed.UnderlyingTupleType!.TypeArguments));
        Assert.Equal("value", Assert.Single(changed.TupleElements).Name);
        Assert.Same(value, changed.TupleElements[0].Type);
    }

    private static TypeParameterSymbol GenericParameter()
    {
        var parameter = Parameter("T", 0);
        Set(parameter, "get_BaseType", null);
        Set(parameter, "get_ConstraintKind", TypeParameterConstraintKind.None);
        Set(parameter, "get_IsReferenceType", false);
        Set(parameter, "get_IsValueType", false);
        return parameter;
    }

    private static NamedTypeSymbol Generic(TypeSymbol argument, TypeSymbol constructed)
    {
        var type = Type("Generic");
        Set(type, "get_TypeArguments", ImmutableArray.Create(argument));
        Set(type, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(constructed, Assert.Single((TypeSymbol[])args![0]!));
            return constructed;
        }));
        return type;
    }

    private static Dictionary<TypeParameterSymbol, TypeSymbol> Map(TypeParameterSymbol parameter, TypeSymbol value)
        => new(ReferenceEqualityComparer.Instance) { [parameter] = value };

    private static NamedTypeSymbol Type(string name)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Interface);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsRefLikeType", false);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsClosed", false);
        Set(type, "get_IsUnboundGenericType", false);
        Set(type, "get_BaseType", null);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
        return type;
    }
}
