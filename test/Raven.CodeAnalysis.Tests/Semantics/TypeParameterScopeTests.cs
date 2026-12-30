using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class TypeParameterScopeTests
{
    [Fact]
    public void EmptyAndUninitializedOwnersExposeNoParameters()
    {
        Assert.Empty(TypeParameterScope.Collect(null));
        var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(method, "get_TypeParameters", default(ImmutableArray<TypeParameterSymbol>));
        Assert.Empty(TypeParameterScope.Collect(method));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NearestOwnerWinsBeforeExplicitSubstitutions(bool preferSubstitutions)
    {
        var outerParameter = Parameter("T", 0);
        var innerParameter = Parameter("U", 0);
        var methodParameter = Parameter("V", 0);
        var outer = Owner("Outer", null, outerParameter, Parameter("U", 1), Parameter("V", 2));
        var inner = Owner("Inner", outer, innerParameter, Parameter("V", 1));
        var method = Method(inner, methodParameter);
        var replacement = Named("Lib", "N.Replacement");
        var supplied = new Dictionary<string, TypeSymbol>(StringComparer.OrdinalIgnoreCase)
        {
            ["T"] = replacement,
            ["Extra"] = replacement
        };

        var scope = TypeParameterScope.Collect(method, supplied, preferSubstitutions);
        Assert.Equal(4, scope.Count);
        Assert.Same(preferSubstitutions ? (TypeSymbol)replacement : outerParameter, scope["T"]);
        Assert.Same(innerParameter, scope["U"]);
        Assert.Same(methodParameter, scope["V"]);
        Assert.Same(replacement, scope["Extra"]);
        Assert.False(scope.ContainsKey("extra"));
        Assert.Equal(2, supplied.Count);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DirectCaseKeepsLocalParametersAndExcludesRoot(bool throughInterface)
    {
        var root = Owner("Root", null, Parameter("T", 0));
        Set(root, "get_IsSealedHierarchy", true);
        var constructed = Named("Test", "Root");
        Set(constructed, "get_ConstructedFrom", root);
        var own = Parameter("U", 0);
        var nested = Owner("Case", root, own);
        if (throughInterface)
            Set(nested, "get_Interfaces", ImmutableArray.Create(constructed));
        else
            Set(nested, "get_BaseType", constructed);

        var local = Parameter("V", 0);
        var scope = TypeParameterScope.Collect(Method(nested, local));
        Assert.False(scope.ContainsKey("T"));
        Assert.Same(own, scope["U"]);
        Assert.Same(local, scope["V"]);
    }

    [Fact]
    public void OrdinaryNestedTypeUnderSealedRootKeepsOuterScope()
    {
        var parameter = Parameter("T", 0);
        var root = Owner("Root", null, parameter);
        Set(root, "get_IsSealedHierarchy", true);
        var nested = Owner("Helper", root);
        Assert.Same(parameter, TypeParameterScope.Collect(nested)["T"]);
    }

    [Fact]
    public void EachQueryReadsCurrentParametersOnce()
    {
        var type = Owner("C", null);
        Assert.Empty(TypeParameterScope.Collect(type));
        var declared = Parameter("T", 0);
        Set(type, "get_TypeParameters", ImmutableArray.Create(declared));
        ((IdentityProxy)type).ReadOnce.Add("get_TypeParameters");
        Assert.Same(declared, TypeParameterScope.Collect(type)["T"]);
    }

    private static NamedTypeSymbol Owner(string name, NamedTypeSymbol? parent, params TypeParameterSymbol[] parameters)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);
        Set(type, "get_ContainingSymbol", parent);
        Set(type, "get_ContainingType", parent);
        Set(type, "get_TypeParameters", parameters.ToImmutableArray());
        Set(type, "get_IsGenericType", parameters.Length != 0);
        Set(type, "get_IsSealedHierarchy", false);
        Set(type, "get_BaseType", null);
        Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return type;
    }

    private static MethodSymbol Method(NamedTypeSymbol parent, TypeParameterSymbol parameter)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(method, "get_ContainingSymbol", parent);
        Set(method, "get_TypeParameters", ImmutableArray.Create(parameter));
        return method;
    }
}
