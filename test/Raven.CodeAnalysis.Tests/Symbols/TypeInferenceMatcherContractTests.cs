using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class TypeInferenceMatcherContractTests
{
    [Fact]
    public void NestedTypeInfersArgumentsFromConstructedOwner()
    {
        var owner = Type("Container");
        var parameter = Parameter("T", 0);
        Set(owner, "get_TypeParameters", ImmutableArray.Create(Parameter("U", 0)));
        Set(owner, "get_Arity", 1);
        var value = Type("Value");
        var nested = Type("Builder");

        NamedTypeSymbol Builder(TypeSymbol element)
        {
            var builder = Type("Builder");
            Set(builder, "get_ConstructedFrom", nested);
            Set(builder, "get_ContainingType", Constructed(owner, element));
            return builder;
        }

        var bounds = new TypeInferenceBounds();
        Assert.True(TypeInferenceMatcher.TryInferFromTypes(new Services(), Builder(parameter), Builder(value), bounds, null));
        Assert.Same(value, bounds[parameter]);
    }

    [Fact]
    public void NonConstructedNamedParameterAndArrayDoNotCrashInference()
    {
        var parameter = Type("Plain");
        var element = Type("Element");
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(array, "get_ElementType", element);
        Set(array, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        var bounds = new TypeInferenceBounds();
        Assert.True(TypeInferenceMatcher.TryInferFromTypes(new Services(), parameter, array, bounds, null));
        Assert.Empty(bounds);
    }

    [Fact]
    public void OrdinaryArgumentsInferBoundsWhileNullAndContextualIdentitySupplyNoEvidence()
    {
        var services = new Services();
        var parameter = Parameter("T", 0);
        var bounds = new TypeInferenceBounds();
        Assert.True(TypeInferenceMatcher.TryInferFromTypes(services, parameter, parameter, bounds, null));
        Assert.Empty(bounds);
        var nullType = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
        Assert.True(TypeInferenceMatcher.TryInferFromTypes(services, parameter, nullType, bounds, null));
        Assert.Empty(bounds);
        var value = Type("Value");
        Assert.True(TypeInferenceMatcher.TryInferFromTypes(services, parameter, value, bounds, null));
        Assert.Same(value, bounds[parameter]);
        Assert.True(TypeInferenceMatcher.TryInferFromTypes(services, parameter, nullType, bounds, null));
        Assert.Same(value, bounds[parameter]);
        Assert.False(TypeInferenceMatcher.TryInferFromTypes(services, parameter,
            Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error), bounds, null));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void TupleInferenceRecursesAndRejectsDifferentLengths(bool mismatch)
    {
        var parameter = Parameter("T", 0);
        var value = Type("Value");
        var expected = new StructuralTupleTypeSymbol([("entry", parameter)]);
        var actual = new StructuralTupleTypeSymbol(mismatch ? [(null, value), (null, value)] : [(null, value)]);
        var bounds = new TypeInferenceBounds();
        Assert.Equal(!mismatch, TypeInferenceMatcher.TryInferFromTypes(new Services(), expected, actual, bounds, null));
        if (!mismatch) Assert.Same(value, bounds[parameter]);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StructuralCallablesCompareRefKindsAndInferParametersAndResult(bool mismatch)
    {
        var parameter = Parameter("T", 0);
        var value = Type("Value");
        var expected = Function(parameter, RefKind.None);
        var actual = Function(value, mismatch ? RefKind.Ref : RefKind.None);
        var bounds = new TypeInferenceBounds();
        Assert.Equal(!mismatch, TypeInferenceMatcher.TryInferFromTypes(new Services(), expected, actual, bounds, null));
        if (!mismatch) Assert.Same(value, bounds[parameter]);
    }

    [Theory]
    [InlineData(VarianceKind.Out, "Base")]
    [InlineData(VarianceKind.In, "Derived")]
    [InlineData(VarianceKind.None, null)]
    public void NamedGenericInferenceHonorsVariance(VarianceKind variance, string? expected)
    {
        var services = new Services();
        var baseType = Type("Base");
        var derivedType = Type("Derived");
        services.Implicit.Add((derivedType, baseType));
        var genericParameter = Parameter("G", 0);
        Set(genericParameter, "get_Variance", variance);
        var definition = Type("Generic");
        Set(definition, "get_TypeParameters", ImmutableArray.Create(genericParameter));
        Set(definition, "get_Arity", 1);
        var inferred = Parameter("T", 0);
        var bounds = new TypeInferenceBounds();
        foreach (var value in new[] { derivedType, baseType })
            Assert.True(TypeInferenceMatcher.TryInferFromTypes(services, Constructed(definition, inferred), Constructed(definition, value), bounds, null));
        if (expected is null) Assert.False(bounds.ContainsKey(inferred));
        else Assert.Equal(expected, bounds[inferred].Name);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StringSuppliesCharEvidenceOnlyForReadOnlySpan(bool readOnly)
    {
        var services = new Services();
        var parameter = Parameter("T", 0);
        var span = Type(readOnly ? "ReadOnlySpan" : "Span");
        var ns = Namespace("System");
        Set(span, "get_ContainingNamespace", ns);
        Set(span, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(parameter));
        var text = Type("String");
        Set(text, "get_SpecialType", SpecialType.System_String);
        Set(text, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        var bounds = new TypeInferenceBounds();
        Assert.True(TypeInferenceMatcher.TryInferFromTypes(services, span, text, bounds, null));
        Assert.Equal(readOnly, bounds.ContainsKey(parameter));
        if (readOnly) Assert.Same(services.Character, bounds[parameter]);
        Assert.Equal(readOnly ? 1 : 0, services.SpecialTypeLookups);
    }

    [Theory]
    [InlineData("IReadOnlyCollection", "System.Collections.Generic", true)]
    [InlineData("IReadOnlyList", "System.Collections.Generic", true)]
    [InlineData("IReadOnlyCollection", "Other.System.Collections.Generic", false)]
    [InlineData("IReadOnlyList", "Other.System.Collections.Generic", false)]
    public void ArrayEvidenceUsesFullCollectionNamespaceIdentity(string name, string ns, bool expected)
    {
        var parameter = Parameter("T", 0);
        var target = Type(name);
        Set(target, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(parameter));
        Set(target, "get_ContainingNamespace", Namespace(ns));
        var element = Type("Item");
        var array = new ArrayTypeSymbolImplementation(null, element, null, null, null, []);
        var bounds = new TypeInferenceBounds();
        Assert.True(TypeInferenceMatcher.TryInferFromTypes(new Services(), target, array, bounds, null));
        Assert.Equal(expected, bounds.ContainsKey(parameter));
        if (expected) Assert.Same(element, bounds[parameter]);
    }

    private static NamespaceSymbol Namespace(string path)
    {
        var parent = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        Set(parent, "get_IsGlobalNamespace", true);
        foreach (var name in path.Split('.'))
        {
            var next = Make<NamespaceSymbol>(SymbolKind.Namespace, name);
            Set(next, "get_IsGlobalNamespace", false);
            Set(next, "get_ContainingNamespace", parent);
            Set(next, "get_ContainingSymbol", parent);
            parent = next;
        }
        return parent;
    }

    private static NamedTypeSymbol Constructed(NamedTypeSymbol definition, TypeSymbol argument)
    {
        var type = Type(definition.Name);
        Set(type, "get_ConstructedFrom", definition);
        Set(type, "get_TypeArguments", ImmutableArray.Create(argument));
        return type;
    }

    internal interface IFunction : TypeSymbol, IStructuralFunctionIdentity { }

    private static TypeSymbol Function(TypeSymbol type, RefKind refKind)
    {
        var function = Make<IFunction>(SymbolKind.Type, "Function", TypeKind.Delegate);
        Set(function, "get_ParameterTypes", ImmutableArray.Create(type));
        Set(function, "get_ParameterRefKinds", ImmutableArray.Create(refKind));
        Set(function, "get_ReturnType", type);
        return function;
    }

    private static NamedTypeSymbol Type(string name)
    {
        var type = Named("A", name);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_Arity", 0);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsClosed", false);
        Set(type, "get_IsUnboundGenericType", false);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_BaseType", null);
        Set(type, "get_IsValueType", true);
        Set(type, "get_IsNullable", false);
        return type;
    }

    private sealed class Services : TypeInferenceMatchingServices
    {
        internal HashSet<(TypeSymbol Source, TypeSymbol Destination)> Implicit { get; } = new();
        internal NamedTypeSymbol Character { get; } = Type("Char");
        internal int SpecialTypeLookups { get; private set; }

        public NamedTypeSymbol GetSpecialType(SpecialType specialType)
        {
            Assert.Equal(SpecialType.System_Char, specialType);
            SpecialTypeLookups++;
            return Character;
        }

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Assert.True(includeUserDefined);
            return ReferenceEquals(source, destination) || Implicit.Contains((source, destination))
                ? new Conversion(isImplicit: true, isIdentity: ReferenceEquals(source, destination)) : Conversion.None;
        }
    }
}
