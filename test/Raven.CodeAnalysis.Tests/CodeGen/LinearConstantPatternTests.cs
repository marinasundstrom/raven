using Raven.CodeAnalysis.CodeGen.Portable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearConstantPatternTests
{
    private static NamedTypeSymbol Primitive(SpecialType special)
    {
        var type = Named("Core", special.ToString());
        Set(type, "get_SpecialType", special);
        Set(type, "get_IsNullable", false);
        return type;
    }

    [Fact]
    public void NullComparisonPeelsBuiltInConversionsButStopsAtUserCode()
    {
        var type = Primitive(SpecialType.System_String);
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, type);
        var value = new BoundDefaultValueExpression(type);
        var user = new BoundConversionExpression(literal, type, new Conversion(isUserDefined: true));
        BoundExpression builtIn = literal;
        for (var i = 0; i < 128; i++)
            builtIn = new BoundConversionExpression(builtIn, type, new Conversion(isReference: true));

        Assert.True(LinearConstantPattern.IsNull(new BoundConstantPattern(builtIn)));
        Assert.False(LinearConstantPattern.IsNull(new BoundConstantPattern(user)));
        Assert.Same(value, LinearConstantPattern.ComparedWithNull(builtIn, value));
        Assert.Same(user, LinearConstantPattern.ComparedWithNull(user, builtIn));
        Assert.Null(LinearConstantPattern.ComparedWithNull(user, value));
    }

    [Fact]
    public void Int64WideningRequiresAnInt32Literal()
    {
        var narrow = Primitive(SpecialType.System_Int32);
        var wide = Primitive(SpecialType.System_Int64);
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, -42, narrow);
        Assert.True(LinearConstantPattern.TryScalar(wide, literal, out var widened));
        Assert.Equal(LinearInstructionKind.Convert64, widened.Conversion);
        Assert.True(LinearConstantPattern.TryScalar(narrow, literal, out var exact));
        Assert.Null(exact.Conversion);
        Assert.False(LinearConstantPattern.TryScalar(wide, new BoundDefaultValueExpression(narrow), out _));
        Assert.False(LinearConstantPattern.TryScalar(narrow, new BoundDefaultValueExpression(wide), out _));
        Assert.False(LinearConstantPattern.TryScalar(wide, new BoundEmptyCollectionExpression(), out _));
    }

    [Theory]
    [InlineData(SpecialType.System_IntPtr)]
    [InlineData(SpecialType.System_UIntPtr)]
    public void NativeWidthAcceptsIntegerLiteralsButNotRuntimeIntegers(SpecialType width)
    {
        var integer = Primitive(SpecialType.System_Int32);
        var input = Primitive(width);
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, integer);
        Assert.True(LinearConstantPattern.TryScalar(input, literal, out var plan));
        Assert.NotNull(plan.Conversion);
        Assert.False(LinearConstantPattern.TryScalar(input, new BoundDefaultValueExpression(integer), out _));
    }

    [Theory]
    [InlineData(SpecialType.System_Single)]
    [InlineData(SpecialType.System_Double)]
    public void FloatingPointSubjectsAcceptIntegerLiteralsButNotRuntimeIntegers(SpecialType width)
    {
        var integer = Primitive(SpecialType.System_Int32);
        var input = Primitive(width);
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, integer);
        Assert.True(LinearConstantPattern.TryScalar(input, literal, out var plan));
        Assert.NotNull(plan.Conversion);
        Assert.False(LinearConstantPattern.TryScalar(input, new BoundDefaultValueExpression(integer), out _));
    }

    [Fact]
    public void EnumComparisonPreservesTheDeclaredType()
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "Choice", TypeKind.Enum);
        Set(type, "get_SpecialType", SpecialType.None);
        Assert.True(LinearConstantPattern.TryScalar(type, new BoundDefaultValueExpression(type), out var plan));
        Assert.Same(type, plan.EnumType);
        Assert.Null(plan.Conversion);
    }

    [Fact]
    public void TextComparisonRequiresTextOnBothSides()
    {
        var text = Primitive(SpecialType.System_String);
        var other = Primitive(SpecialType.System_Boolean);
        var value = new BoundDefaultValueExpression(text);
        Assert.True(LinearConstantPattern.IsText(text, value));
        Assert.False(LinearConstantPattern.IsText(other, value));
        Assert.False(LinearConstantPattern.IsText(text, new BoundDefaultValueExpression(other)));
        Assert.False(LinearConstantPattern.TryScalar(text, value, out _));
        Assert.True(LinearConstantPattern.TryScalar(other, new BoundDefaultValueExpression(other), out _));
    }
}
