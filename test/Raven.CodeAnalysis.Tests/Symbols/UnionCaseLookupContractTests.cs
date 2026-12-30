using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Facts = Raven.CodeAnalysis.ResultFacts;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class UnionCaseLookupContractTests
{
    [Theory]
    [InlineData("Error,Failure", "Failure")]
    [InlineData("Failure,Error", "Failure")]
    [InlineData("Error", "Error")]
    [InlineData("Ok", null)]
    public void FailureLookupPrefersCanonicalNameAndFallsBackToLegacyError(string names, string? expected)
    {
        var union = Union();
        var cases = names.Split(',').Select(name => Case(union, name)).ToImmutableArray();
        Set(union, "get_DeclaredCaseTypes", cases);
        var selected = cases.SingleOrDefault(item => item.Name == expected);
        Assert.Same(selected, Facts.FindFailureCase(union));
        Assert.Equal(selected is not null, Facts.TryFindFailureCaseType(union, out var projected));
        Assert.Same(selected, projected);
    }

    [Fact]
    public void DeclaredCasesTakePrecedenceOverVariantFallbackWithoutPeIdentity()
    {
        var union = Union();
        var declared = Case(union, "Some");
        var fallback = Case(union, "Some");
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(declared));
        Set(union, "get_Variants", ImmutableArray.Create<TypeSymbol>(fallback));
        Assert.True(UnionSymbolExtensions.TryFindUnionCaseType(union, "Some", out var found));
        Assert.Same(declared, found);
    }

    [Fact]
    public void DefinitionDeclaredCasesRemainAvailableToConstructedCarriers()
    {
        var definition = Union();
        var constructed = Union();
        var variant = Case(definition, "Some");
        Set(definition, "get_DeclaredCaseTypes", ImmutableArray.Create(variant));
        Set(constructed, "get_ConstructedFrom", definition);
        Assert.True(UnionSymbolExtensions.TryFindUnionCaseType(constructed, "Some", out var found));
        Assert.Same(variant, found);
    }

    [Fact]
    public void VariantFallbackIsOrdinalAndAlsoWorksFromACase()
    {
        var union = Union();
        var variant = Case(union, "Some");
        Set(union, "get_Variants", ImmutableArray.Create<TypeSymbol>(variant));
        Assert.True(UnionSymbolExtensions.TryFindUnionCaseType(variant, "Some", out var found));
        Assert.Same(variant, found);
        Assert.False(UnionSymbolExtensions.TryFindUnionCaseType(union, "some", out found));
        Assert.Null(found);
    }

    [Fact]
    public void GenericCaseProjectsByUnionParameterName()
    {
        var union = Union();
        var first = Parameter("T", 0);
        var second = Parameter("E", 1);
        var parameter = Parameter("E", 0);
        var argument = Named("Test", "Error");
        var expected = Named("Test", "Projected");
        Set(union, "get_TypeParameters", ImmutableArray.Create(first, second));
        Set(union, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(Named("Test", "Value"), argument));
        var variant = Case(union, "Failure");
        Set(variant, "get_IsGenericType", true);
        Set(variant, "get_TypeParameters", ImmutableArray.Create(parameter));
        Set(variant, "Construct", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(argument, Assert.Single((TypeSymbol[])args![0]!));
            return expected;
        }));
        Set(union, "get_Variants", ImmutableArray.Create<TypeSymbol>(variant));
        Assert.True(UnionSymbolExtensions.TryFindUnionCaseType(union, "Failure", out var found));
        Assert.Same(expected, found);
    }

    [Fact]
    public void CarrierLookupSkipsStaticAndWrongArityAndReportsMissingConstructor()
    {
        var union = Union();
        var variant = Case(union, "Some");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", variant);
        MethodSymbol Constructor(bool isStatic, params ParameterSymbol[] parameters)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
            Set(method, "get_IsStatic", isStatic);
            Set(method, "get_Parameters", parameters.ToImmutableArray());
            return method;
        }
        var expected = Constructor(false, parameter);
        Set(union, "get_Constructors", ImmutableArray.Create(Constructor(true, parameter), Constructor(false), expected));
        Assert.True(UnionSymbolExtensions.TryGetUnionCarrierConstructor(union, variant, out var found));
        Assert.Same(expected, found);
        Set(union, "get_Constructors", ImmutableArray<MethodSymbol>.Empty);
        Assert.False(UnionSymbolExtensions.TryGetUnionCarrierConstructor(union, variant, out found));
        Assert.Null(found);
    }

    private static UnionSymbol Union()
    {
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice");
        Set(union, "get_IsUnion", true);
        Set(union, "get_IsNullable", false);
        Set(union, "get_ConstructedFrom", union);
        Set(union, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(union, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray<UnionCaseTypeSymbol>.Empty);
        Set(union, "get_Variants", ImmutableArray<TypeSymbol>.Empty);
        return union;
    }

    private static UnionCaseTypeSymbol Case(UnionSymbol union, string name)
    {
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, name);
        Set(variant, "get_Union", union);
        Set(variant, "get_IsUnionCase", true);
        Set(variant, "get_IsUnion", false);
        Set(variant, "get_IsNullable", false);
        Set(variant, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(variant, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        return variant;
    }
}
