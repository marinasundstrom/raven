using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class UnionImportFactsContractTests
{
    [Theory]
    [InlineData("Choice", "Choice_Some`1", true, "Some")]
    [InlineData("Choice", "ChoiceSome`2", true, "Some")]
    [InlineData("Choice", "Other`1", false, "Other")]
    [InlineData("Choice", "Choice", false, "Choice")]
    [InlineData("Choice", "choice_Some", false, "choice_Some")]
    public void LogicalCaseNamePreservesLegacyAndSeparatedMetadata(string union, string metadata, bool expected, string logical)
    {
        Assert.Equal(expected, UnionFacts.TryGetLogicalCaseNameFromMetadata(union, metadata, out var actual));
        Assert.Equal(logical, actual);
    }

    [Theory]
    [InlineData("", "")]
    [InlineData("value", "Value")]
    [InlineData("Value", "Value")]
    [InlineData("éclair", "Éclair")]
    public void CasePropertyNameCapitalizesOnlyTheFirstCharacter(string name, string expected)
        => Assert.Equal(expected, UnionFacts.GetCasePropertyName(name));

    [Theory]
    [InlineData("_value")]
    [InlineData("123name")]
    [InlineData("Éclair")]
    public void CasePropertyNameReusesUnchangedNames(string name)
        => Assert.Same(name, UnionFacts.GetCasePropertyName(name));

    [Fact]
    public void CasePropertyNamePreservesLongSuffix()
    {
        var suffix = new string('x', 65536);
        Assert.Equal("É" + suffix, UnionFacts.GetCasePropertyName("é" + suffix));
    }

    [Theory]
    [InlineData("named", 0, 2, "named")]
    [InlineData("", 0, 1, "value")]
    [InlineData("", 0, 2, "item1")]
    [InlineData("", 8, 10, "item9")]
    public void MissingParameterNamesUseStableDefaults(string name, int ordinal, int count, string expected)
        => Assert.Equal(expected, UnionFacts.GetCaseParameterName(name, ordinal, count));

    [Theory]
    [InlineData("<Tag>", "Tag", true, false)]
    [InlineData("_Some_Payload", "SomePayload", false, true)]
    [InlineData("<tag>", "tag", false, false)]
    [InlineData("PayloadSuffix", "PayloadSuffix", false, false)]
    [InlineData("", "", false, false)]
    public void FieldNormalizationAndClassificationAreOrdinal(string name, string normalized, bool tag, bool payload)
    {
        Assert.Equal(normalized, UnionFieldUtilities.NormalizeFieldName(name));
        Assert.Equal(tag, UnionFieldUtilities.IsTagFieldName(name));
        Assert.Equal(payload, UnionFieldUtilities.IsPayloadFieldName(name));
    }

    [Theory]
    [InlineData("Some_Value", "<SomeValuePayload>")]
    [InlineData("SomeValue", "<Some_ValuePayload>")]
    [InlineData("SomeValue", "_SomeValue_Payload")]
    public void PayloadLookupPrefersExactSpellingOverNormalizedNames(string name, string otherName)
    {
        var union = MetadataSymbolFixture.Named("Fixture", "Choice");
        var caseType = MetadataSymbolFixture.Make<UnionCaseTypeSymbol>(SymbolKind.Type, name);
        var other = MetadataSymbolFixture.Make<FieldSymbol>(SymbolKind.Field, otherName);
        var exact = MetadataSymbolFixture.Make<FieldSymbol>(SymbolKind.Field, UnionFieldUtilities.GetPayloadFieldName(name));
        MetadataSymbolFixture.Set(union, "GetMembers", ImmutableArray.Create<Symbol>(other, exact));
        Assert.Same(exact, UnionFieldUtilities.TryGetPayloadField(union, caseType));
    }

    [Fact]
    public void LegacyPayloadWithSeparatorsBeatsUnrelatedFallback()
    {
        var union = MetadataSymbolFixture.Named("Fixture", "Choice");
        var caseType = MetadataSymbolFixture.Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Some_Value");
        var other = MetadataSymbolFixture.Make<FieldSymbol>(SymbolKind.Field, "<OtherPayload>");
        var legacy = MetadataSymbolFixture.Make<FieldSymbol>(SymbolKind.Field, "_Some_Value_Pay_load");
        MetadataSymbolFixture.Set(union, "GetMembers", ImmutableArray.Create<Symbol>(other, legacy));
        Assert.Same(legacy, UnionFieldUtilities.TryGetPayloadField(union, caseType));
    }

    [Fact]
    public void PayloadLookupPrefersCaseSpecificFieldThenFallsBack()
    {
        var union = MetadataSymbolFixture.Named("Fixture", "Choice");
        var caseType = MetadataSymbolFixture.Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Some");
        var other = MetadataSymbolFixture.Make<FieldSymbol>(SymbolKind.Field, "<OtherPayload>");
        var matching = MetadataSymbolFixture.Make<FieldSymbol>(SymbolKind.Field, "<SomePayload>");
        MetadataSymbolFixture.Set(union, "GetMembers", ImmutableArray.Create<Symbol>(other, matching));
        Assert.Same(matching, UnionFieldUtilities.TryGetPayloadField(union, caseType));
        Assert.Same(other, UnionFieldUtilities.TryGetAnyPayloadField(union));
        Assert.Same(matching, UnionFieldUtilities.GetRequiredPayloadField(union, caseType));
        MetadataSymbolFixture.Set(union, "GetMembers", ImmutableArray.Create<Symbol>(other));
        Assert.Same(other, UnionFieldUtilities.TryGetPayloadField(union, caseType));
        MetadataSymbolFixture.Set(union, "GetMembers", ImmutableArray<Symbol>.Empty);
        Assert.Null(UnionFieldUtilities.TryGetPayloadField(union, caseType));
        Assert.Throws<InvalidOperationException>(() => UnionFieldUtilities.GetRequiredPayloadField(union, caseType));
    }

    [Fact]
    public void ProviderMustBePublicNonGenericInterface()
    {
        var union = MetadataSymbolFixture.Named("Fixture", "Choice");
        var invalid = MetadataSymbolFixture.Named("Fixture", "IUnionMembers");
        var valid = MetadataSymbolFixture.Named("Fixture", "IUnionMembers");
        foreach (var type in new[] { invalid, valid })
        {
            MetadataSymbolFixture.Set(type, "get_TypeKind", TypeKind.Interface);
            MetadataSymbolFixture.Set(type, "get_DeclaredAccessibility", Accessibility.Public);
        }
        MetadataSymbolFixture.Set(invalid, "get_Arity", 1);
        MetadataSymbolFixture.Set(valid, "get_Arity", 0);
        MetadataSymbolFixture.Set(union, "GetMembers", ImmutableArray.Create<Symbol>(invalid, valid));
        Assert.Same(valid, UnionFacts.GetMemberProvider(union));
        MetadataSymbolFixture.Set(valid, "get_DeclaredAccessibility", Accessibility.Private);
        Assert.Null(UnionFacts.GetMemberProvider(union));
        Assert.Empty(UnionFacts.GetProviderFactories(union));
    }

    [Theory]
    [InlineData(true, Accessibility.Public, RefKind.None, false, true, true)]
    [InlineData(true, Accessibility.Public, RefKind.In, false, true, true)]
    [InlineData(false, Accessibility.Public, RefKind.None, false, true, false)]
    [InlineData(true, Accessibility.Private, RefKind.None, false, true, false)]
    [InlineData(true, Accessibility.Public, RefKind.Ref, false, true, false)]
    [InlineData(true, Accessibility.Public, RefKind.Out, false, true, false)]
    [InlineData(true, Accessibility.Public, RefKind.None, true, true, false)]
    [InlineData(true, Accessibility.Public, RefKind.None, false, false, false)]
    public void ProviderFactoriesRequireThePublicStaticUnionContract(bool isStatic, Accessibility accessibility,
        RefKind refKind, bool generic, bool returnsUnion, bool expected)
    {
        var union = MetadataSymbolFixture.Named("Fixture", "Choice");
        var provider = MetadataSymbolFixture.Named("Fixture", "IUnionMembers");
        MetadataSymbolFixture.Set(provider, "get_TypeKind", TypeKind.Interface);
        MetadataSymbolFixture.Set(provider, "get_DeclaredAccessibility", Accessibility.Public);
        MetadataSymbolFixture.Set(provider, "get_Arity", 0);
        MetadataSymbolFixture.Set(union, "GetMembers", ImmutableArray.Create<Symbol>(provider));
        var parameter = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        MetadataSymbolFixture.Set(parameter, "get_RefKind", refKind);
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Create");
        MetadataSymbolFixture.Set(method, "get_IsStatic", isStatic);
        MetadataSymbolFixture.Set(method, "get_DeclaredAccessibility", accessibility);
        MetadataSymbolFixture.Set(method, "get_TypeParameters", generic
            ? ImmutableArray.Create(MetadataSymbolFixture.Parameter("T", 0)) : ImmutableArray<TypeParameterSymbol>.Empty);
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        MetadataSymbolFixture.Set(method, "get_ReturnType", returnsUnion ? union : MetadataSymbolFixture.Named("Fixture", "Other"));
        MetadataSymbolFixture.Set(provider, "GetMembers", ImmutableArray.Create<Symbol>(method));
        var factories = UnionFacts.GetProviderFactories(union);
        if (expected) Assert.Same(method, Assert.Single(factories));
        else Assert.Empty(factories);
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.Empty(UnionFacts.GetProviderFactories(union));
    }

    [Fact]
    public void NullTypeQueriesHaveNoUnion()
    {
        Assert.False(UnionFacts.IsUnionType(null));
        Assert.False(UnionFacts.IsUnionCaseType(null));
        Assert.False(UnionFacts.TryGetCaseUnionType(null, out var union));
        Assert.Null(union);
        Assert.False(UnionFacts.UsesCarrierRepresentation(null));
        Assert.Equal("Choice_Some", UnionFacts.GetCaseMetadataBaseName("Choice", "Some"));
        Assert.Equal("<SomePayload>", UnionFieldUtilities.GetPayloadFieldName("Some"));
    }
}
