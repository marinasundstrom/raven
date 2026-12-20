using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using LiteralExtensions = Raven.CodeAnalysis.SymbolExtensions;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class ExpressionConversionContractTests
{
    [Theory]
    [InlineData(SpecialType.System_Int32, false, false, true)]
    [InlineData(SpecialType.System_Int64, false, false, false)]
    [InlineData(SpecialType.System_Int64, true, false, true)]
    [InlineData(SpecialType.System_Byte, true, false, true)]
    [InlineData(SpecialType.System_Char, true, false, false)]
    [InlineData(SpecialType.System_Int32, false, true, false)]
    public void ConstantFallbackRespectsSourceAndDestination(SpecialType kind, bool enumDestination, bool implicitOrdinary, bool expectsConstant)
    {
        var source = Type(kind);
        var destination = Make<NamedTypeSymbol>(SymbolKind.Type, "Destination", enumDestination ? TypeKind.Enum : TypeKind.Struct);
        var services = new Services { Ordinary = new Conversion(isImplicit: implicitOrdinary, isNumeric: true) };
        var expression = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, source);

        var result = BoundExpressionConversions.Classify(services, expression, destination, includeUserDefined: false);

        Assert.Equal(expectsConstant ? services.Constant : services.Ordinary, result);
        Assert.Equal(expectsConstant ? 1 : 0, services.ConstantCalls);
        var needsEnumCheck = !implicitOrdinary && kind is SpecialType.System_Int64 or SpecialType.System_Byte;
        Assert.Equal(needsEnumCheck ? 1 : 0, services.Normalizations);
        Assert.False(services.IncludeUserDefined);
        Assert.Same(destination, services.Destination);
        if (expectsConstant)
        {
            Assert.Same(source, services.Source);
            Assert.Equal(42, services.Value);
        }
        Assert.Same(source, expression.Type);
    }

    [Fact]
    public void ExplicitConstantFallbackDoesNotReplaceOrdinaryConversion()
    {
        var source = Type(SpecialType.System_Int32);
        var destination = Type(SpecialType.System_Byte);
        var services = new Services { Constant = new Conversion(isNumeric: true) };
        var expression = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 256, source);
        Assert.Equal(services.Ordinary, BoundExpressionConversions.Classify(services, expression, destination));
        Assert.True(services.IncludeUserDefined);
        Assert.Equal(1, services.ConstantCalls);
    }

    [Fact]
    public void NonConstantExpressionRetainsOrdinaryConversion()
    {
        var source = Type(SpecialType.System_Int32);
        var services = new Services();
        Assert.Equal(services.Ordinary, BoundExpressionConversions.Classify(services, new BoundErrorExpression(source), source));
        Assert.Equal(0, services.ConstantCalls);
    }

    [Theory]
    [InlineData(true, 0)]
    [InlineData(false, 1)]
    public void CheckedContextControlsConstantFallback(bool isChecked, int expectedCalls)
    {
        var source = Type(SpecialType.System_Int32);
        var wide = Type(SpecialType.System_Int64);
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, (long)int.MaxValue + 1, wide);
        var expression = new BoundConversionExpression(literal, source, new Conversion(isNumeric: true));
        var services = new Services { Checked = isChecked };
        var result = BoundExpressionConversions.Classify(services, expression, source);
        Assert.Equal(expectedCalls, services.ConstantCalls);
        Assert.Equal(isChecked ? services.Ordinary : services.Constant, result);
        Assert.Same(expression, services.CheckedExpression);
        if (!isChecked)
            Assert.Equal(int.MinValue, services.Value);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NormalizedEnumDestinationEnablesWideIntegerConstants(bool nullable)
    {
        var source = Type(SpecialType.System_Int64);
        var destination = Type(SpecialType.None);
        var enumType = Make<NamedTypeSymbol>(SymbolKind.Type, "Flags", TypeKind.Enum);
        Set(enumType, "get_BaseType", null);
        Set(enumType, "get_IsValueType", true);
        Set(enumType, "get_IsReferenceType", false);
        TypeSymbol normalized = nullable
            ? new Raven.CodeAnalysis.Symbols.NullableTypeSymbol(enumType, null, null, null, [])
            : enumType;
        var services = new Services { Normalized = normalized };
        var expression = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0L, source);
        Assert.Equal(services.Constant, BoundExpressionConversions.Classify(services, expression, destination));
        Assert.Equal(1, services.ConstantCalls);
        Assert.Same(destination, services.Destination);
        Assert.Equal(0L, services.Value);
    }

    [Fact]
    public void LiteralUnwrappingPreservesNullAndUnderlyingIdentity()
    {
        var source = Type(SpecialType.System_Int32);
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Constants");
        var literal = new Raven.CodeAnalysis.Symbols.LiteralTypeSymbol(source, 42, assembly);
        Assert.Null(LiteralExtensions.UnwrapLiteralType(null));
        Assert.Same(source, LiteralExtensions.UnwrapLiteralType(source));
        Assert.Same(source, LiteralExtensions.UnwrapLiteralType(literal));
        var services = new Services();
        var expression = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, literal);
        Assert.Equal(services.Constant, BoundExpressionConversions.Classify(services, expression, source));
        Assert.Same(source, services.Source);
        Assert.Same(literal, expression.Type);
    }

    private static NamedTypeSymbol Type(SpecialType special)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, special.ToString(), TypeKind.Struct);
        Set(type, "get_SpecialType", special);
        Set(type, "get_EnumUnderlyingType", null);
        return type;
    }

    private sealed class Services : ExpressionConversionServices
    {
        public Conversion Ordinary { get; init; } = Conversion.None;
        public Conversion Constant { get; init; } = new(isImplicit: true, isNumeric: true);
        public TypeSymbol? Normalized { get; init; }
        public bool Checked { get; init; } = true;
        public BoundExpression? CheckedExpression { get; private set; }
        public bool IncludeUserDefined { get; private set; }
        public int ConstantCalls { get; private set; }
        public TypeSymbol? Source { get; private set; }
        public TypeSymbol? Destination { get; private set; }
        public object? Value { get; private set; }

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            IncludeUserDefined = includeUserDefined;
            Destination = destination;
            return Ordinary;
        }

        public int Normalizations { get; private set; }

        public TypeSymbol NormalizeDestination(TypeSymbol destination)
        {
            Normalizations++;
            return Normalized ?? destination;
        }

        public bool IsChecked(BoundExpression expression)
        {
            CheckedExpression = expression;
            return Checked;
        }

        public Conversion ClassifyConstantConversion(TypeSymbol source, object? value, TypeSymbol destination)
        {
            ConstantCalls++;
            Source = source;
            Value = value;
            Assert.Same(Destination, destination);
            return Constant;
        }
    }
}
