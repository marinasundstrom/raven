using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class LookupIdentityContractTests
{
    [Fact]
    public void ProviderKeyDoesNotReadSignatureAndIncludesGenericArguments()
    {
        var method = Make<ProviderMethod>(SymbolKind.Method, "Map");
        MetadataSymbolFixture.Set(method, "get_ShallowDeclarationLookupKey", "fixture:42");
        MetadataSymbolFixture.Set(method, "get_Arity", 1);
        MetadataSymbolFixture.Set(method, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(Named("Int32")));
        Assert.Equal("MP:fixture:42|1|T:|Int32", SymbolExtensions.GetShallowLookupIdentityKey(method));
    }

    [Fact]
    public void MethodFallbackSeparatesFullSignatureFromDeclarationSignature()
    {
        var definition = Method("Map", Named("Int32"), RefKind.Ref);
        var view = Method("Map", Named("String"), RefKind.Out);
        MetadataSymbolFixture.Set(view, "get_OriginalDefinition", definition);
        MetadataSymbolFixture.Set(view, "get_ReturnType", Named("Boolean"));
        Assert.Equal("M:|Map|0||Ref:T:|Int32", SymbolExtensions.GetShallowLookupIdentityKey(view));
        Assert.Equal("M:|Map|0||Out:T:|String|T:|Boolean", SymbolExtensions.GetLookupIdentityKey(view));
    }

    [Fact]
    public void PropertyShallowKeyDoesNotReadPropertyType()
    {
        var property = Make<PropertySymbol>(SymbolKind.Property, "Item");
        MetadataSymbolFixture.Set(property, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.Equal("P:|Item|", SymbolExtensions.GetShallowLookupIdentityKey(property));
        MetadataSymbolFixture.Set(property, "get_Type", Named("Int32"));
        Assert.Equal("P:|Item||T:|Int32", SymbolExtensions.GetLookupIdentityKey(property));
    }

    [Fact]
    public void UnderlyingSymbolControlsIdentity()
    {
        var alias = Make<Symbol>(SymbolKind.Type, "Alias");
        MetadataSymbolFixture.Set(alias, "get_UnderlyingSymbol", Named("Int32"));
        Assert.Equal("T:|Int32", SymbolExtensions.GetLookupIdentityKey(alias));
        Assert.Equal("T:|Int32", SymbolExtensions.GetShallowLookupIdentityKey(alias));
    }

    [Fact]
    public void NestedGenericTypesRetainNamespaceAndArguments()
    {
        var outer = Named("Outer");
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Collections");
        MetadataSymbolFixture.Set(ns, "get_ContainingNamespace", Make<NamespaceSymbol>(SymbolKind.Namespace, "Example"));
        MetadataSymbolFixture.Set(outer, "get_ContainingNamespace", ns);
        var nested = Named("Inner");
        MetadataSymbolFixture.Set(nested, "get_ContainingType", outer);
        MetadataSymbolFixture.Set(nested, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(Named("Int32")));
        Assert.Equal("T:T:Example.Collections|Outer|Inner<T:|Int32>", SymbolExtensions.GetLookupIdentityKey(nested));
    }

    [Fact]
    public void PointerDepthDistinguishesOtherwiseIdenticalOverloads()
    {
        var element = Named("Char");
        var pointer = new PointerTypeSymbolImplementation(element);
        var nested = new PointerTypeSymbolImplementation(pointer);
        var methods = new TypeSymbol[] { element, pointer, nested }
            .Select(type => Method("Append", type, RefKind.None)).ToArray();
        foreach (var method in methods)
            MetadataSymbolFixture.Set(method, "get_ReturnType", element);

        Assert.Equal(3, methods.Select(m => m.GetLookupIdentityKey()).Distinct().Count());
        Assert.Equal(3, methods.Select(m => m.GetShallowLookupIdentityKey()).Distinct().Count());
    }

    [Theory]
    [InlineData(1)]
    [InlineData(2)]
    public void ArrayRankIsPartOfIdentity(int rank)
    {
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array");
        MetadataSymbolFixture.Set(array, "get_Rank", rank);
        MetadataSymbolFixture.Set(array, "get_ElementType", Named("Int32"));
        Assert.Equal($"A:{rank}:T:|Int32", SymbolExtensions.GetLookupIdentityKey(array));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StructuralSetsHaveOrderIndependentKeys(bool intersection)
    {
        var elements = ImmutableArray.Create<TypeSymbol>(Named("Z"), Named("A"));
        TypeSymbol type = intersection
            ? Make<IntersectionTypeSymbol>(SymbolKind.Type, "Intersection")
            : Make<StructuralUnionTypeSymbol>(SymbolKind.Type, "Union");
        MetadataSymbolFixture.Set(type, "get_ConstituentTypes", elements);
        var expected = $"{(intersection ? "SI" : "SU")}:[T:|A;T:|Z]";
        Assert.Equal(expected, SymbolExtensions.GetLookupIdentityKey(type));
        MetadataSymbolFixture.Set(type, "get_ConstituentTypes", elements.Reverse().ToImmutableArray());
        Assert.Equal(expected, SymbolExtensions.GetLookupIdentityKey(type));
    }

    [Fact]
    public void TypeParameterIncludesOwnerName()
    {
        var parameter = Make<TypeParameterSymbol>(SymbolKind.Type, "T");
        MetadataSymbolFixture.Set(parameter, "get_ContainingSymbol", Make<Symbol>(SymbolKind.Method, "Map"));
        Assert.Equal("TP:Map:T", SymbolExtensions.GetLookupIdentityKey(parameter));
    }

    [Fact]
    public void OtherSymbolsUseKindAndMetadataName()
    {
        Assert.Equal("Field:value", SymbolExtensions.GetLookupIdentityKey(Make<Symbol>(SymbolKind.Field, "value")));
    }

    [Fact]
    public void StructuralFunctionAndReturnProjectionRetainSignature()
    {
        var function = new StructuralFunctionTypeSymbol([Named("Int32")], [RefKind.In], Named("Boolean"), Named("Object"));
        Assert.Equal("SF:[In:T:|Int32]->T:|Boolean", SymbolExtensions.GetLookupIdentityKey(function));
        var projection = Make<FunctionReturnTypeSymbol>(SymbolKind.Type, "Return");
        MetadataSymbolFixture.Set(projection, "get_FunctionType", function);
        Assert.Equal("FR:SF:[In:T:|Int32]->T:|Boolean", SymbolExtensions.GetLookupIdentityKey(projection));
    }

    [Fact]
    public void StructuralTuplePreservesElementOrderWithoutNames()
    {
        var tuple = new StructuralTupleTypeSymbol([("first", Named("Int32")), ("second", Named("String"))]);
        Assert.Equal("ST:[T:|Int32;T:|String]", SymbolExtensions.GetLookupIdentityKey(tuple));
    }

    private static NamedTypeSymbol Named(string name)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name);
        MetadataSymbolFixture.Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        return type;
    }

    private static MethodSymbol Method(string name, TypeSymbol parameterType, RefKind refKind)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        MetadataSymbolFixture.Set(parameter, "get_Type", parameterType);
        MetadataSymbolFixture.Set(parameter, "get_RefKind", refKind);
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        MetadataSymbolFixture.Set(method, "get_Arity", 0);
        MetadataSymbolFixture.Set(method, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        return method;
    }

    private static T Make<T>(SymbolKind kind, string name) where T : class
    {
        var value = MetadataSymbolFixture.Make<T>(kind, name);
        MetadataSymbolFixture.Set(value, "get_UnderlyingSymbol", value);
        return value;
    }

    internal interface ProviderMethod : MethodSymbol, IMethodLookupIdentity { }
}
