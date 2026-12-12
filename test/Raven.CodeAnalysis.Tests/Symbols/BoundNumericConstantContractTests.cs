using System.Reflection;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class BoundNumericConstantContractTests
{
    [Theory]
    [InlineData((int)BinaryOperatorKind.Addition, int.MaxValue, 1, int.MinValue)]
    [InlineData((int)BinaryOperatorKind.Division, 84, 2, 42)]
    [InlineData((int)BinaryOperatorKind.Modulo, -85, 43, -42)]
    public void LoweringMaterializesValidResultsWithTheirDeclaredType(int kind, int left, int right, int expected)
    {
        var expression = Binary((BinaryOperatorKind)kind, left, right, SpecialType.System_Int32);
        var literal = Assert.IsType<BoundLiteralExpression>(NumericConstantLowering.Fold(expression));
        Assert.Same(expression.Type, literal.Type);
        Assert.Equal(expected, Assert.IsType<int>(literal.Value));
    }

    [Fact]
    public void LoweringPreservesInvalidAndUserDefinedOperations()
    {
        var overflow = Binary(BinaryOperatorKind.Addition | BinaryOperatorKind.Checked, int.MaxValue, 1, SpecialType.System_Int32);
        var zero = Binary(BinaryOperatorKind.Division, 1, 0, SpecialType.System_Int32);
        var method = Make<MethodSymbol>(SymbolKind.Method, "op_Addition");
        var user = Binary(BinaryOperatorKind.Addition, Literal(1), Literal(2), Type(SpecialType.System_Int32), method);
        Assert.Same(overflow, NumericConstantLowering.Fold(overflow));
        Assert.Same(zero, NumericConstantLowering.Fold(zero));
        Assert.Same(user, NumericConstantLowering.Fold(user));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void LoweringHonorsNestedCheckedOperationsInsideUncheckedAddition(bool conversion)
    {
        BoundExpression operand = conversion
            ? new BoundConversionExpression(Literal(256), Type(SpecialType.System_Byte), new Conversion(isNumeric: true), false, true)
            : Unary(BoundUnaryOperatorKind.CheckedUnaryMinus, Literal(int.MinValue));
        var expression = Binary(BinaryOperatorKind.Addition, operand, Literal(1), Type(SpecialType.System_Int32));
        Assert.Same(expression, NumericConstantLowering.Fold(expression));
    }

    [Theory]
    [InlineData((int)BinaryOperatorKind.Addition, 40, 2, 42)]
    [InlineData((int)BinaryOperatorKind.Subtraction, 44, 2, 42)]
    [InlineData((int)BinaryOperatorKind.Multiplication, 21, 2, 42)]
    [InlineData((int)BinaryOperatorKind.Division, 84, 2, 42)]
    [InlineData((int)BinaryOperatorKind.Modulo, -85, 43, -42)]
    [InlineData((int)BinaryOperatorKind.BitwiseAnd, 63, 42, 42)]
    [InlineData((int)BinaryOperatorKind.BitwiseOr, 40, 2, 42)]
    [InlineData((int)BinaryOperatorKind.BitwiseXor, 43, 1, 42)]
    [InlineData((int)BinaryOperatorKind.ShiftLeft, 21, 1, 42)]
    [InlineData((int)BinaryOperatorKind.ShiftLeft, 1, 32, 1)]
    [InlineData((int)BinaryOperatorKind.ShiftLeft, 1, -1, int.MinValue)]
    [InlineData((int)BinaryOperatorKind.ShiftRight, -1, 31, -1)]
    [InlineData((int)BinaryOperatorKind.UnsignedShiftRight, -1, 31, 1)]
    public void IntegerOperationsPreserveCheckedAndUncheckedResults(int kindValue, int left, int right, int expected)
    {
        var kind = (BinaryOperatorKind)kindValue;
        var expression = Binary(kind, left, right, SpecialType.System_Int32);
        AssertConstant(expression, expected, true);
        AssertConstant(expression, expected, false);
    }

    [Theory]
    [InlineData((int)BinaryOperatorKind.Addition)]
    [InlineData((int)BinaryOperatorKind.Multiplication)]
    public void CheckedOverflowIsReportedAndUncheckedWraps(int kindValue)
    {
        var kind = (BinaryOperatorKind)kindValue;
        var expression = Binary(kind, int.MaxValue, kind == BinaryOperatorKind.Addition ? 1 : 2, SpecialType.System_Int32);
        AssertStatus(expression, BoundNumericConstantEvaluator.Status.Overflow);
        AssertConstant(expression, kind == BinaryOperatorKind.Addition ? int.MinValue : -2, false);
    }

    [Theory]
    [InlineData((int)BinaryOperatorKind.Division)]
    [InlineData((int)BinaryOperatorKind.Modulo)]
    public void IntegerDivisionByZeroHasDistinctStatus(int kind)
        => AssertStatus(Binary((BinaryOperatorKind)kind, 1, 0, SpecialType.System_Int32), BoundNumericConstantEvaluator.Status.DivisionByZero);

    [Theory]
    [InlineData(SpecialType.System_SByte, -1, (sbyte)-1)]
    [InlineData(SpecialType.System_Byte, 255, (byte)255)]
    [InlineData(SpecialType.System_Int16, -32768, (short)-32768)]
    [InlineData(SpecialType.System_UInt16, 65535, (ushort)65535)]
    [InlineData(SpecialType.System_Int32, 42, 42)]
    [InlineData(SpecialType.System_UInt32, 42, 42U)]
    [InlineData(SpecialType.System_Int64, 42, 42L)]
    [InlineData(SpecialType.System_UInt64, 42, 42UL)]
    [InlineData(SpecialType.System_Single, 42, 42F)]
    [InlineData(SpecialType.System_Double, 42, 42D)]
    public void NumericConversionsKeepBoxedStorageType(SpecialType target, int value, object expected)
        => AssertConstant(Convert(Literal(value), target), expected);

    [Theory]
    [InlineData(SpecialType.System_Byte, 256)]
    [InlineData(SpecialType.System_SByte, 128)]
    [InlineData(SpecialType.System_UInt16, 65536)]
    [InlineData(SpecialType.System_Int16, 32768)]
    public void NarrowingOverflowAndWrapping(SpecialType target, int value)
    {
        AssertStatus(Convert(Literal(value), target), BoundNumericConstantEvaluator.Status.Overflow);
        Assert.Equal(BoundNumericConstantEvaluator.Status.Constant,
            BoundNumericConstantEvaluator.Evaluate(Convert(Literal(value), target), _ => false, out _));
    }

    [Fact]
    public void CharacterConversionsUseUnsignedSixteenBitStorage()
    {
        AssertConstant(Convert(Literal('A', SpecialType.System_Char), SpecialType.System_Int32), 65);
        AssertConstant(Convert(Literal('A', SpecialType.System_Char), SpecialType.System_Single), 65f);
        AssertConstant(Convert(Literal(65), SpecialType.System_Char), 'A');
        AssertStatus(Convert(Literal(65536), SpecialType.System_Char), BoundNumericConstantEvaluator.Status.Overflow);
        AssertConstant(Convert(Literal(65536), SpecialType.System_Char), '\0', false);
    }

    [Fact]
    public void DecimalArithmeticAndConversionPreserveDecimal()
    {
        AssertConstant(Binary(BinaryOperatorKind.Addition, 40m, 2m, SpecialType.System_Decimal), 42m);
        AssertConstant(Convert(Literal(42), SpecialType.System_Decimal), 42m);
        AssertStatus(Binary(BinaryOperatorKind.Addition, decimal.MaxValue, 1m, SpecialType.System_Decimal), BoundNumericConstantEvaluator.Status.Overflow, false);
        AssertStatus(Binary(BinaryOperatorKind.Division, 1m, 0m, SpecialType.System_Decimal), BoundNumericConstantEvaluator.Status.DivisionByZero);
    }

    [Fact]
    public void FloatingArithmeticPreservesSingleAndDouble()
    {
        AssertConstant(Binary(BinaryOperatorKind.Addition, 40f, 2f, SpecialType.System_Single), 42f);
        AssertConstant(Binary(BinaryOperatorKind.Division, 1d, 0d, SpecialType.System_Double), double.PositiveInfinity);
        AssertConstant(Convert(Literal(42.9d), SpecialType.System_Int32), 42);
        AssertConstant(Convert(Literal(-42.9m), SpecialType.System_Int32), -42);
    }

    [Theory]
    [InlineData(double.PositiveInfinity)]
    [InlineData(double.NaN)]
    [InlineData(1e100)]
    public void UncheckedOutOfRangeFloatingConversionDefersToBackend(double value)
    {
        AssertStatus(Convert(Literal(value), SpecialType.System_Int32), BoundNumericConstantEvaluator.Status.Overflow);
        AssertStatus(Convert(Literal(value), SpecialType.System_Int32), BoundNumericConstantEvaluator.Status.NotConstant, false);
    }

    [Theory]
    [InlineData((int)BoundUnaryOperatorKind.UnaryPlus, -42, -42)]
    [InlineData((int)BoundUnaryOperatorKind.UnaryMinus, -42, 42)]
    [InlineData((int)BoundUnaryOperatorKind.CheckedUnaryMinus, -42, 42)]
    [InlineData((int)BoundUnaryOperatorKind.BitwiseNot, -43, 42)]
    public void UnaryOperationsPreserveValue(int kind, int value, int expected)
        => AssertConstant(Unary((BoundUnaryOperatorKind)kind, Literal(value)), expected);

    [Fact]
    public void UnaryNegationOverflowAndFloatingNegation()
    {
        AssertStatus(Unary(BoundUnaryOperatorKind.UnaryMinus, Literal(int.MinValue)), BoundNumericConstantEvaluator.Status.Overflow);
        AssertConstant(Unary(BoundUnaryOperatorKind.UnaryMinus, Literal(int.MinValue)), int.MinValue, false);
        AssertConstant(Unary(BoundUnaryOperatorKind.UnaryMinus, Literal(42f, SpecialType.System_Single)), -42f);
        AssertConstant(Unary(BoundUnaryOperatorKind.UnaryMinus, Literal(42d, SpecialType.System_Double)), -42d);
        AssertConstant(Unary(BoundUnaryOperatorKind.UnaryMinus, Literal(42m, SpecialType.System_Decimal)), -42m);
    }

    [Fact]
    public void NativeIntegerConstantsArePortableAcrossPointerWidths()
    {
        AssertConstant(Convert(Literal(42), SpecialType.System_IntPtr), (nint)42);
        AssertConstant(Convert(Literal(42), SpecialType.System_UIntPtr), (nuint)42);
        AssertStatus(Convert(Literal(long.MaxValue), SpecialType.System_IntPtr), BoundNumericConstantEvaluator.Status.NotConstant);
        AssertStatus(Binary(BinaryOperatorKind.ShiftLeft, (nint)1, 1, SpecialType.System_IntPtr), BoundNumericConstantEvaluator.Status.NotConstant);
    }

    [Fact]
    public void IdentityAndParenthesesPreserveLiteralIncludingNull()
    {
        var literal = Literal(null);
        var expression = new BoundConversionExpression(new BoundParenthesizedExpression(literal), literal.Type!, new Conversion(isIdentity: true, isImplicit: true));
        AssertConstant(expression, null);
    }

    [Fact]
    public void NonConstantOperandPropagatesWithoutEvaluatingLaterOperand()
    {
        var type = Type(SpecialType.System_Int32);
        var expression = Binary(BinaryOperatorKind.Addition, new BoundDefaultValueExpression(type),
            Binary(BinaryOperatorKind.Division, 1, 0, SpecialType.System_Int32), type);
        AssertStatus(expression, BoundNumericConstantEvaluator.Status.NotConstant);
    }

    [Fact]
    public void UserDefinedBinaryOperatorIsNeverEvaluated()
    {
        var type = Type(SpecialType.System_Int32);
        var method = Make<MethodSymbol>(SymbolKind.Method, "op_Addition");
        AssertStatus(Binary(BinaryOperatorKind.Addition, Literal(1), Literal(2), type, method), BoundNumericConstantEvaluator.Status.NotConstant);
    }

    [Fact]
    public void ConstantStorageAccessesRetainDeclaredValues()
    {
        var type = Type(SpecialType.System_Int32);
        var local = Make<LocalSymbol>(SymbolKind.Local, "local");
        Set(local, "get_Type", type);
        Set(local, "get_IsConst", true);
        Set(local, "get_ConstantValue", 42);
        AssertConstant(new BoundLocalAccess(local), 42);
        var field = Make<FieldSymbol>(SymbolKind.Field, "field");
        Set(field, "get_Type", type);
        Set(field, "get_IsConst", true);
        Set(field, "GetConstantValue", 42);
        AssertConstant(new BoundFieldAccess(field), 42);
        AssertConstant(new BoundMemberAccessExpression(null, field), 42);
    }

    [Fact]
    public void UserDefinedAndNonNumericConversionsAreNotExecuted()
    {
        var user = new BoundConversionExpression(Literal(42), Type(SpecialType.System_Int32), new Conversion(isUserDefined: true));
        AssertStatus(user, BoundNumericConstantEvaluator.Status.NotConstant);
        var reference = new BoundConversionExpression(Literal(42), Type(SpecialType.System_Int32), new Conversion(isReference: true));
        AssertStatus(reference, BoundNumericConstantEvaluator.Status.NotConstant);
    }

    [Fact]
    public void WideUnsignedShiftsUseSixtyFourBitMasks()
    {
        AssertConstant(Binary(BinaryOperatorKind.UnsignedShiftRight, -1L, 63, SpecialType.System_Int64), 1L);
        AssertConstant(Binary(BinaryOperatorKind.ShiftLeft, 1L, 64, SpecialType.System_Int64), 1L);
    }

    [Fact]
    public void ConversionAndBinaryCheckedContextReceiveTheirOwnNodes()
    {
        var expression = Convert(Binary(BinaryOperatorKind.Addition, 40, 2, SpecialType.System_Int32), SpecialType.System_Byte);
        var seen = new List<BoundExpression>();
        Assert.Equal(BoundNumericConstantEvaluator.Status.Constant,
            BoundNumericConstantEvaluator.Evaluate(expression, node => { seen.Add(node); return true; }, out var value));
        Assert.Equal((byte)42, value);
        Assert.Equal(new[] { expression.Expression, expression }, seen);
    }

    private static void AssertConstant(BoundExpression expression, object? expected, bool check = true)
    {
        Assert.Equal(BoundNumericConstantEvaluator.Status.Constant, BoundNumericConstantEvaluator.Evaluate(expression, _ => check, out var value));
        Assert.Equal(expected, value);
        Assert.Equal(expected?.GetType(), value?.GetType());
    }

    private static void AssertStatus(BoundExpression expression, BoundNumericConstantEvaluator.Status expected, bool check = true)
    {
        Assert.Equal(expected, BoundNumericConstantEvaluator.Evaluate(expression, _ => check, out var value));
        Assert.Null(value);
    }

    private static NamedTypeSymbol Type(SpecialType special)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, special.ToString(), TypeKind.Struct);
        Set(type, "get_SpecialType", special);
        Set(type, "get_EnumUnderlyingType", null);
        return type;
    }

    private static BoundLiteralExpression Literal(object? value, SpecialType special = SpecialType.System_Int32)
        => new(BoundLiteralExpressionKind.NumericLiteral, value, Type(special));

    private static BoundConversionExpression Convert(BoundExpression expression, SpecialType target)
        => new(expression, Type(target), new Conversion(isNumeric: true, isImplicit: true));

    private static BoundBinaryExpression Binary(BinaryOperatorKind kind, object left, object right, SpecialType type)
        => Binary(kind, Literal(left, type), Literal(right, type), Type(type));

    private static BoundBinaryExpression Binary(BinaryOperatorKind kind, BoundExpression left, BoundExpression right, TypeSymbol type, MethodSymbol? method = null)
    {
        var op = (BoundBinaryOperator)typeof(BoundBinaryOperator).GetConstructors(BindingFlags.Instance | BindingFlags.NonPublic).Single()
            .Invoke([kind, type, type, type, method]);
        return new(left, op, right);
    }

    private static BoundUnaryExpression Unary(BoundUnaryOperatorKind kind, BoundExpression operand)
    {
        var op = (BoundUnaryOperator)typeof(BoundUnaryOperator).GetConstructors(BindingFlags.Instance | BindingFlags.NonPublic).Single()
            .Invoke([kind, operand.Type, operand.Type]);
        return new(op, operand);
    }
}
