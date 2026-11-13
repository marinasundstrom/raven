using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadConversionRankingContractTests
{
    [Fact]
    public void ClassDistanceUsesIdentityAndBaseChain()
    {
        var root = Type("Root");
        var parent = Type("Parent", root);
        var child = Type("Child", parent);
        Assert.Equal(0, OverloadConversionRanking.GetInheritanceDistance(child, child));
        Assert.Equal(1, OverloadConversionRanking.GetInheritanceDistance(child, parent));
        Assert.Equal(2, OverloadConversionRanking.GetInheritanceDistance(child, root));
        Assert.Equal(int.MaxValue, OverloadConversionRanking.GetInheritanceDistance(null, root));
        Assert.Equal(int.MaxValue, OverloadConversionRanking.GetInheritanceDistance(root, child));
    }

    [Fact]
    public void InterfaceDistanceUsesShortestDeclaredPathAndStopsOnCycles()
    {
        var root = Type("IRoot", kind: TypeKind.Interface);
        var middle = Type("IMiddle", kind: TypeKind.Interface);
        Set(middle, "get_Interfaces", ImmutableArray.Create(root));
        var child = Type("Child");
        Set(child, "get_Interfaces", ImmutableArray.Create(middle, root));
        Set(child, "get_AllInterfaces", ImmutableArray.Create(middle, root));
        Assert.Equal(1, OverloadConversionRanking.GetInheritanceDistance(child, root));
        Set(child, "get_Interfaces", ImmutableArray.Create(middle));
        Assert.Equal(2, OverloadConversionRanking.GetInheritanceDistance(child, root));
        Set(middle, "get_Interfaces", ImmutableArray.Create(middle));
        Assert.Equal(int.MaxValue, OverloadConversionRanking.GetInheritanceDistance(child, root));
        Set(child, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Assert.Equal(int.MaxValue, OverloadConversionRanking.GetInheritanceDistance(child, root));
    }

    [Fact]
    public void InterfaceInheritedThroughClassBaseRemainsReachable()
    {
        var contract = Type("IContract", kind: TypeKind.Interface);
        var parent = Type("Parent");
        Set(parent, "get_Interfaces", ImmutableArray.Create(contract));
        Set(parent, "get_AllInterfaces", ImmutableArray.Create(contract));
        var child = Type("Child", parent);
        Set(child, "get_AllInterfaces", ImmutableArray.Create(contract));
        Assert.Equal(2, OverloadConversionRanking.GetInheritanceDistance(child, contract));

        var intermediate = Type("IIntermediate", kind: TypeKind.Interface);
        var indirect = Type("IIndirect", kind: TypeKind.Interface);
        Set(intermediate, "get_Interfaces", ImmutableArray.Create(contract));
        Set(indirect, "get_Interfaces", ImmutableArray.Create(intermediate));
        Set(child, "get_Interfaces", ImmutableArray.Create(indirect));
        Set(child, "get_AllInterfaces", ImmutableArray.Create(indirect, intermediate, contract));
        Assert.Equal(2, OverloadConversionRanking.GetInheritanceDistance(child, contract));

        Set(child, "get_Interfaces", ImmutableArray.Create(contract));
        Assert.Equal(1, OverloadConversionRanking.GetInheritanceDistance(child, contract));
    }

    [Theory]
    [InlineData("none", int.MaxValue, "conversion does not exist")]
    [InlineData("identity", 0, "identity")]
    [InlineData("numeric", 1, "numeric")]
    [InlineData("pointer", 1, "pointer")]
    [InlineData("reference", 2, "reference")]
    [InlineData("boxing", 3, "boxing")]
    [InlineData("user-defined", 4, "user-defined")]
    [InlineData("unboxing", 5, "explicit unboxing")]
    [InlineData("union", 10, "union")]
    [InlineData("alias", 10, "alias")]
    [InlineData("implicit", 10, "implicit")]
    [InlineData("explicit", 10, "explicit implicit")]
    public void ConversionScoreAndDescriptionPreserveKinds(string kind, int score, string description)
    {
        var conversion = kind == "none" ? Conversion.None : new Conversion(
            isImplicit: kind is not ("unboxing" or "explicit"),
            isIdentity: kind == "identity", isNumeric: kind == "numeric", isPointer: kind == "pointer",
            isReference: kind == "reference", isBoxing: kind == "boxing", isUserDefined: kind == "user-defined",
            isUnboxing: kind == "unboxing", isDiscriminatedUnion: kind == "union", isAlias: kind == "alias");
        Assert.Equal(score, OverloadConversionRanking.GetConversionScore(conversion));
        Assert.Equal(description, OverloadConversionRanking.DescribeConversion(conversion));
    }

    [Fact]
    public void CombinedFlagsKeepScorePrecedenceAndAllDescriptionParts()
    {
        var conversion = new Conversion(isIdentity: true, isNumeric: true, isPointer: true,
            isReference: true, isBoxing: true, isUserDefined: true, isUnboxing: true,
            isDiscriminatedUnion: true, isAlias: true);
        Assert.Equal(0, OverloadConversionRanking.GetConversionScore(conversion));
        Assert.Equal("explicit identity, numeric, reference, boxing, unboxing, pointer, union, user-defined, alias",
            OverloadConversionRanking.DescribeConversion(conversion));
    }

    private static NamedTypeSymbol Type(string name, NamedTypeSymbol? parent = null, TypeKind kind = TypeKind.Class)
    {
        var type = Named("A", name);
        Set(type, "get_TypeKind", kind);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
        Set(type, "get_BaseType", parent);
        Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return type;
    }
}
