using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearConstantsTests
{
    private readonly LinearBodyBuilder builder = new(null);
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("Value");

    [Fact]
    public void ScalarAcceptsSignedAndUnsignedLimitsAndText()
    {
        object[] values = [sbyte.MinValue, byte.MaxValue, short.MinValue, ushort.MaxValue, int.MinValue, uint.MaxValue,
            long.MinValue, ulong.MaxValue, nint.MinValue, nuint.MaxValue, -0.0f, double.NaN, false, ""];
        foreach (var value in values)
            Assert.True(LinearConstants.TryScalar(value, null, null, builder, syntax), value.GetType().Name);
    }

    [Fact]
    public void OtherLiteralsRemainAvailableForDedicatedLowering()
    {
        object?[] values = [null, 'A', 1m, new object()];
        foreach (var value in values)
            Assert.False(LinearConstants.TryScalar(value, null, null, builder, syntax));
        Assert.Null(builder.LastKind);
    }

    [Theory]
    [InlineData(SpecialType.System_Int32, 42, true)]
    [InlineData(SpecialType.System_Single, -1.5f, true)]
    [InlineData(SpecialType.System_Double, 2.5, true)]
    [InlineData(SpecialType.System_Int32, 42L, false)]
    [InlineData(SpecialType.System_Single, 1.5, false)]
    [InlineData(SpecialType.System_Double, 1.5f, false)]
    public void FieldRequiresMatchingPayload(SpecialType specialType, object payload, bool accepted)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "Number", TypeKind.Struct);
        Set(type, "get_SpecialType", specialType);
        var member = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(member, "get_IsConst", true);
        Set(member, "get_Type", type);
        Set(member, "GetConstantValue", payload);
        Assert.Equal(accepted, LinearConstants.TryField(member, null, builder, syntax));
        Assert.Equal(accepted, builder.LastKind.HasValue);
    }

    [Fact]
    public void EnumValueIsReadOnlyWhenTargetSupportsEnums()
    {
        var member = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(member, "get_IsConst", true);
        Set(member, "get_Type", Make<NamedTypeSymbol>(SymbolKind.Type, "Choice", TypeKind.Enum));
        Assert.False(LinearConstants.TryField(member, new([], []), builder, syntax));
        Assert.Null(builder.LastKind);

        Set(member, "GetConstantValue", 5);
        Assert.True(LinearConstants.TryField(member, new([], [], [EmissionDeclarationKind.Enum]), builder, syntax));
    }

    [Fact]
    public void OrdinaryFieldSkipsConstantLookup()
    {
        var member = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(member, "get_IsConst", false);
        Assert.False(LinearConstants.TryField(member, null, builder, syntax));
        Assert.Null(builder.LastKind);
    }
}
