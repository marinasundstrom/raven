using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class RuntimeSelfTypesContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MarkerIdentityRequiresEnabledCapabilityAndExactMetadataIdentity(bool enabled)
    {
        var services = new Services { HasNativeSelfContract = enabled };
        Assert.Equal(enabled, RuntimeSelfTypes.IsSelf(services, Marker()));
        Assert.False(RuntimeSelfTypes.IsSelf(services, Type("Native.Self", "Other")));
        Assert.False(RuntimeSelfTypes.IsSelf(services, Type("Native.Other", "Runtime")));
        services.RuntimeSelfTypeContract = null;
        Assert.False(RuntimeSelfTypes.IsSelf(services, Marker()));
    }

    [Theory]
    [InlineData(1, 12)]
    [InlineData(2, null)]
    public void ArraySubstitutionRetainsRankAndFixedLength(int rank, int? length)
    {
        var marker = Marker();
        var array = new ArrayTypeSymbolImplementation(null, marker, null, null, null, [], rank, length);
        var implementing = Type("Implementation");
        var services = new Services { Canonical = Type("Canonical") };
        var substituted = Assert.IsAssignableFrom<ArrayTypeSymbol>(RuntimeSelfTypes.Substitute(services, array, implementing));
        Assert.Same(services.Canonical, substituted.ElementType);
        Assert.Equal(rank, substituted.Rank);
        Assert.Equal(length, substituted.FixedLength);
        Assert.Same(implementing, services.LastImplementingType);
        Assert.Same(marker, array.ElementType);
    }

    [Fact]
    public void DisabledCapabilityPreservesIdentityWithoutCallingReconstruction()
    {
        var marker = Marker();
        var array = new ArrayTypeSymbolImplementation(null, marker, null, null, null, [], 1, 12);
        var services = new Services { HasNativeSelfContract = false };
        Assert.Same(array, RuntimeSelfTypes.Substitute(services, array, Type("Implementation")));
        Assert.Equal(0, services.ArrayCreations);
        Assert.Null(services.LastImplementingType);
        Assert.False(RuntimeSelfTypes.Contains(services, array));
    }

    [Fact]
    public void DisabledCapabilitySkipsSignatureAndTypeArgumentLookup()
    {
        var services = new Services { HasNativeSelfContract = false };
        // These symbols throw if the compiler requests their unbound members.
        var method = Make<MethodSymbol>(SymbolKind.Method, "Call");
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "Unbound");
        Assert.Same(type, RuntimeSelfTypes.SignatureOwner(services, type, method));
        Assert.False(RuntimeSelfTypes.Contains(services, method));
        Assert.False(RuntimeSelfTypes.Contains(services, type));
        Assert.Same(type, RuntimeSelfTypes.Substitute(services, type, type));
    }

    [Fact]
    public void NamedGenericSubstitutionRebuildsArgumentsUsingItsDefinition()
    {
        var marker = Marker();
        var definition = Type("Box");
        var constructed = Type("Box");
        var implementing = Type("Implementation");
        var expected = Type("Rebuilt");
        var unchanged = Type("Other");
        Set(constructed, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(unchanged, marker));
        Set(constructed, "get_ConstructedFrom", definition);
        Set(definition, "Construct", new Func<object?[]?, object?>(arguments =>
        {
            Assert.Collection((TypeSymbol[])arguments![0]!,
                first => Assert.Same(unchanged, first),
                second => Assert.Same(implementing, second));
            return expected;
        }));
        Assert.Same(expected, RuntimeSelfTypes.Substitute(new Services(), constructed, implementing));
        Assert.Same(marker, constructed.TypeArguments[1]);
        Assert.Same(implementing, RuntimeSelfTypes.Substitute(new Services(), implementing, implementing));
    }

    [Theory]
    [InlineData(false, false, true)]
    [InlineData(true, false, false)]
    [InlineData(true, true, true)]
    public void SelfConformanceRequiresTheImplementingOwner(bool enabled, bool redeclares, bool expected)
    {
        var contract = Type("Contract");
        Set(contract, "get_TypeKind", TypeKind.Interface);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Current");
        Set(property, "get_Type", Marker());
        Set(contract, "GetMembers", ImmutableArray.Create<Symbol>(property));
        var parent = Type("Parent");
        Set(parent, "get_Interfaces", ImmutableArray.Create(contract));
        Set(parent, "get_AllInterfaces", ImmutableArray.Create(contract));
        var derived = Type("Derived");
        Set(derived, "get_BaseType", parent);
        Set(derived, "get_AllInterfaces", ImmutableArray.Create(contract));
        if (redeclares) Set(derived, "get_Interfaces", ImmutableArray.Create(contract));
        var services = new Services { HasNativeSelfContract = enabled };
        Set(property, "get_ContainingType", contract);
        Assert.Same(!enabled || redeclares ? derived : parent, RuntimeSelfTypes.SignatureOwner(services, derived, property));
        Assert.Same(redeclares ? derived : parent, RuntimeSelfTypes.ConformanceOwner(derived, contract));
        Assert.Equal(enabled, RuntimeSelfTypes.HasSelfContract(services, contract));
        Assert.Equal(expected, RuntimeSelfTypes.SatisfiesConstraint(services, derived, contract));
    }

    [Fact]
    public void MethodContainsMarkerInEitherReturnOrParameterType()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Call");
        var value = Type("Value");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", Marker());
        Set(method, "get_ReturnType", value);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        Assert.True(RuntimeSelfTypes.Contains(new Services(), method));
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.False(RuntimeSelfTypes.Contains(new Services(), method));
        Set(method, "get_ReturnType", Marker());
        Assert.True(RuntimeSelfTypes.Contains(new Services(), method));
    }

    [Fact]
    public void UnionAndIntersectionBoundsKeepUniversalAndExistentialRules()
    {
        var first = Type("First");
        var second = Type("Second");
        var union = Make<StructuralUnionTypeSymbol>(SymbolKind.Type, "Union");
        var intersection = Make<IntersectionTypeSymbol>(SymbolKind.Type, "Intersection");
        Set(union, "get_ConstituentTypes", ImmutableArray.Create<TypeSymbol>(first, second));
        Set(intersection, "get_ConstituentTypes", ImmutableArray.Create<TypeSymbol>(first, second));
        var services = new Services { HasNativeSelfContract = false };
        Assert.False(RuntimeSelfTypes.SatisfiesConstraint(services, union, first));
        Assert.True(RuntimeSelfTypes.SatisfiesConstraint(services, first, union));
        Assert.False(RuntimeSelfTypes.SatisfiesConstraint(services, first, intersection));
        Assert.True(RuntimeSelfTypes.SatisfiesConstraint(services, intersection, first));
    }

    [Fact]
    public void RecursiveCompoundConstraintStopsAtTheDepthGuard()
    {
        var parameter = Parameter("T", 0);
        ((IdentityProxy)(object)parameter).ReadOnce.Clear();
        var union = Make<StructuralUnionTypeSymbol>(SymbolKind.Type, "Union");
        Set(union, "get_ConstituentTypes", ImmutableArray.Create<TypeSymbol>(parameter));
        Set(parameter, "get_ConstraintTypes", ImmutableArray.Create<TypeSymbol>(union));
        Assert.False(RuntimeSelfTypes.SatisfiesConstraint(new Services(), parameter, Type("Root")));
    }

    private static NamedTypeSymbol Marker() => Type("Native.Self", "Runtime");

    private static NamedTypeSymbol Type(string name, string assembly = "A")
    {
        var type = Named(assembly, name);
        Set(type, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, assembly));
        Set(type, "get_BaseType", null);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsReferenceType", true);
        return type;
    }

    private sealed class Services : RuntimeSelfTypeServices
    {
        public bool HasNativeSelfContract { get; init; } = true;
        public RuntimeSelfTypeContract? RuntimeSelfTypeContract { get; set; } = new("Runtime", "Native.Self");
        internal TypeSymbol? Canonical { get; init; }
        internal TypeSymbol? LastImplementingType { get; private set; }
        internal int ArrayCreations { get; private set; }
        public TypeSymbol SelfImplementingType(TypeSymbol type)
        {
            LastImplementingType = type;
            return Canonical ?? type;
        }
        public TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank = 1, int? fixedLength = null)
        {
            ArrayCreations++;
            return new ArrayTypeSymbolImplementation(null, elementType, null, null, null, [], rank, fixedLength);
        }
    }
}
