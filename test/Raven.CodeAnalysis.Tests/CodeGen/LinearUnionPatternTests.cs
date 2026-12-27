using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearUnionPatternTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DeclarationRequiresExactlyOneCompatibleExtractor(bool byRefType)
    {
        var carrier = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        Set(carrier, "get_IsUnion", true);
        var value = Named("Core", "Value");
        var pattern = new BoundDeclarationPattern(value, new BoundDiscardDesignator(value));
        TypeSymbol output = byRefType ? new RefTypeSymbol(value) : value;
        var valid = Extractor(output);
        var wrongDirection = Extractor(output, RefKind.Ref);
        var wrongResult = Extractor(output, result: SpecialType.System_Int32);
        var wrongReceiver = Extractor(output, isStatic: true);

        MethodSymbol? Resolve(params Symbol[] candidates)
        {
            Members(carrier, "TryGetValue", candidates);
            return LinearUnionPattern.Extractor(carrier, pattern);
        }

        Assert.Null(Resolve());
        Assert.Null(Resolve(wrongDirection, wrongResult, wrongReceiver));
        Assert.Same(valid, Resolve(wrongDirection, valid, wrongResult, wrongReceiver));
        Assert.Null(Resolve(valid, Extractor(output)));
    }

    [Fact]
    public void BoundCasesAndMembersKeepTheSelectedOverload()
    {
        var carrier = Make<UnionSymbol>(SymbolKind.Type, "Choice");
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Some");
        var selected = Extractor(variant);
        var pattern = new BoundDeclarationPattern(variant, new BoundDiscardDesignator(variant));
        Assert.Same(selected, LinearUnionPattern.Extractor(carrier, new BoundCasePattern(variant, selected, [])));
        Assert.Same(selected, LinearUnionPattern.Extractor(carrier, new BoundUnionMemberPattern(carrier, variant, selected, pattern)));
        Assert.Null(LinearUnionPattern.Extractor(carrier, new BoundDiscardPattern(carrier)));
    }

    [Theory]
    [InlineData("item", "Item")]
    [InlineData("Item", "Item")]
    [InlineData("ålder", "Ålder")]
    public void OnlyOnePropertyMaySupplyTheNamedPayload(string parameter, string name)
    {
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Some");
        var property = Make<PropertySymbol>(SymbolKind.Property, name);
        var other = Make<FieldSymbol>(SymbolKind.Field, name);
        Members(variant, name, other);
        Assert.Null(UnionPatternTargets.CaseProperty(variant, parameter));
        Members(variant, name, other, property);
        Assert.Same(property, UnionPatternTargets.CaseProperty(variant, parameter));
        Members(variant, name, property, Make<PropertySymbol>(SymbolKind.Property, name));
        Assert.Null(UnionPatternTargets.CaseProperty(variant, parameter));
    }

    private static void Members(NamedTypeSymbol owner, string name, params Symbol[] candidates)
    {
        Set(owner, "GetMembers", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal(name, Assert.Single(args!));
            return candidates.ToImmutableArray();
        }));
    }

    private static MethodSymbol Extractor(TypeSymbol output, RefKind direction = RefKind.Out,
        SpecialType result = SpecialType.System_Boolean, bool isStatic = false)
    {
        var returnType = Named("Core", result.ToString());
        Set(returnType, "get_SpecialType", result);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_RefKind", direction);
        Set(parameter, "get_Type", output);
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGetValue");
        Set(method, "get_IsStatic", isStatic);
        Set(method, "get_ReturnType", returnType);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        return method;
    }
}
