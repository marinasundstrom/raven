using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

public sealed class TypeSyntaxLookupTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(SyntaxKind.BoolKeyword, SpecialType.System_Boolean)]
    [InlineData(SyntaxKind.ByteKeyword, SpecialType.System_Byte)]
    [InlineData(SyntaxKind.SByteKeyword, SpecialType.System_SByte)]
    [InlineData(SyntaxKind.ShortKeyword, SpecialType.System_Int16)]
    [InlineData(SyntaxKind.UShortKeyword, SpecialType.System_UInt16)]
    [InlineData(SyntaxKind.IntKeyword, SpecialType.System_Int32)]
    [InlineData(SyntaxKind.UIntKeyword, SpecialType.System_UInt32)]
    [InlineData(SyntaxKind.LongKeyword, SpecialType.System_Int64)]
    [InlineData(SyntaxKind.ULongKeyword, SpecialType.System_UInt64)]
    [InlineData(SyntaxKind.NIntKeyword, SpecialType.System_IntPtr)]
    [InlineData(SyntaxKind.NUIntKeyword, SpecialType.System_UIntPtr)]
    [InlineData(SyntaxKind.FloatKeyword, SpecialType.System_Single)]
    [InlineData(SyntaxKind.DoubleKeyword, SpecialType.System_Double)]
    [InlineData(SyntaxKind.DecimalKeyword, SpecialType.System_Decimal)]
    [InlineData(SyntaxKind.ObjectKeyword, SpecialType.System_Object)]
    [InlineData(SyntaxKind.StringKeyword, SpecialType.System_String)]
    [InlineData(SyntaxKind.UnitKeyword, SpecialType.System_Unit)]
    public void BuiltInTypeUsesItsSpecialTypeWithoutMetadataNameLookup(SyntaxKind keyword, SpecialType expected)
    {
        var services = new Services();
        var syntax = SyntaxFactory.PredefinedType(SyntaxFactory.Token(keyword));
        Assert.Same(services.Special, TypeSyntaxLookup.ResolveTypeArgument(services, syntax));
        Assert.Equal([expected], services.Requested);
        Assert.Empty(services.Names);
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetCharResolvesToSystemChar()
    {
        var services = new Services();
        var syntax = SyntaxFactory.PredefinedType(SyntaxFactory.CharKeyword);
        Assert.Same(services.Special, TypeSyntaxLookup.ResolvePredefinedType(services, syntax));
        Assert.Equal([SpecialType.System_Char], services.Requested);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrCharDoesNotRequestAHostType()
    {
        var services = new Services { SupportsCharKeyword = new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR).SupportsCharKeyword };
        var syntax = SyntaxFactory.PredefinedType(SyntaxFactory.CharKeyword);
        Assert.Same(services.ErrorTypeSymbol, TypeSyntaxLookup.ResolvePredefinedType(services, syntax));
        Assert.Empty(services.Requested);
    }

    [Fact, Trait("Target", "Shared")]
    public void InvalidKeywordDoesNotRequestSpecialTypeNone()
    {
        var services = new Services();
        var syntax = SyntaxFactory.PredefinedType(SyntaxFactory.Identifier("Invalid"));
        Assert.Same(services.ErrorTypeSymbol, TypeSyntaxLookup.ResolvePredefinedType(services, syntax));
        Assert.Empty(services.Requested);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("Read<int, N . Item, Missing, ()>()")]
    [InlineData("source.Read<int, N . Item, Missing, ()>()")]
    public void ExplicitArgumentsPreserveOrderAndUnresolvedSlots(string text)
    {
        var services = new Services();
        var invocation = Assert.Single(SyntaxTree.ParseText(text).GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>());
        var arguments = TypeSyntaxLookup.GetExplicitTypeArguments(services, invocation);
        Assert.Equal(4, arguments.Length);
        Assert.Same(services.Special, arguments[0]);
        Assert.Same(services.Item, arguments[1]);
        Assert.Same(services.ErrorTypeSymbol, arguments[2]);
        Assert.Same(services.Special, arguments[3]);
        Assert.Equal([SpecialType.System_Int32, SpecialType.System_Unit], services.Requested);
        Assert.Equal(["N.Item", "Missing"], services.Names);
    }

    [Fact, Trait("Target", "Shared")]
    public void NonGenericCallsDoNotRequestTypes()
    {
        var services = new Services();
        var invocation = Assert.Single(SyntaxTree.ParseText("source.Read()").GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>());
        Assert.Empty(TypeSyntaxLookup.GetExplicitTypeArguments(services, invocation));
        Assert.Empty(TypeSyntaxLookup.GetExplicitTypeArguments(services, null));
        Assert.Empty(services.Requested);
        Assert.Empty(services.Names);
    }

    private sealed class Services : TypeSyntaxLookupServices
    {
        public bool SupportsCharKeyword { get; init; } = new DotNetRuntimeContract(CompilationOptions.DotNet).SupportsCharKeyword;
        public TypeSymbol ErrorTypeSymbol { get; } = Make<NamedTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        internal NamedTypeSymbol Special { get; } = Named("Core", "Special");
        internal NamedTypeSymbol Item { get; } = Named("Lib", "N.Item");
        internal List<SpecialType> Requested { get; } = [];
        internal List<string> Names { get; } = [];

        public NamedTypeSymbol GetSpecialType(SpecialType specialType)
        {
            Requested.Add(specialType);
            return Special;
        }

        public NamedTypeSymbol? GetTypeByMetadataName(string metadataName)
        {
            Names.Add(metadataName);
            return metadataName == "N.Item" ? Item : null;
        }
    }
}
