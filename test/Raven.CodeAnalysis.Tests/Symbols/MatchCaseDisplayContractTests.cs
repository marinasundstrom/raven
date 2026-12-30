using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class MatchCaseDisplayContractTests
{
    [Fact]
    public void ConstructedCaseUsesOriginalDefinitionName()
    {
        var original = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Some");
        var constructed = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "InstantiatedSome");
        Set(constructed, "get_OriginalDefinition", original);
        Assert.Equal("Some", MatchCaseDisplay.ForDiscriminatedUnionCase(constructed));
    }

    [Fact]
    public void MissingCaseDefinitionUsesTheCaseItself()
    {
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "None");
        Set(variant, "get_OriginalDefinition", null);
        Assert.Equal("None", MatchCaseDisplay.ForDiscriminatedUnionCase(variant));
    }

    [Fact]
    public void NestedCasePayloadUsesDotAndOriginalNames()
    {
        var outer = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Error");
        var original = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Missing");
        var payload = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "MissingOfString");
        Set(payload, "get_OriginalDefinition", original);
        Set(payload, "get_IsUnionCase", true);
        Assert.Equal("Error(.Missing)", MatchCaseDisplay.ForDiscriminatedUnionCasePayload(outer, payload));
    }

    [Theory]
    [InlineData((int)SpecialType.System_Int32, "int")]
    [InlineData((int)SpecialType.System_Boolean, "bool")]
    [InlineData((int)SpecialType.System_String, "string")]
    public void OrdinaryPayloadUsesLanguageKeywords(int specialType, string display)
    {
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Value");
        var payload = Make<NamedTypeSymbol>(SymbolKind.Type, "RuntimeName", TypeKind.Class);
        Set(payload, "get_SpecialType", (SpecialType)specialType);
        Set(payload, "get_IsUnionCase", false);
        Set(payload, "get_Arity", 0);
        Set(payload, "ToFullyQualifiedMetadataName", (SpecialType)specialType switch
        {
            SpecialType.System_Int32 => "System.Int32",
            SpecialType.System_Boolean => "System.Boolean",
            _ => "System.String"
        });
        Assert.Equal($"Value({display})", MatchCaseDisplay.ForDiscriminatedUnionCasePayload(variant, payload));
    }
}
