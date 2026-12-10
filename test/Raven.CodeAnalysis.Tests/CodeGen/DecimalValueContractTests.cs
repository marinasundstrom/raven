using DecimalContract = Raven.CodeAnalysis.CodeGen.Portable.DecimalValueContracts;

using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class DecimalValueContractTests
{
    [Fact]
    public void LiteralConstructionPreservesAllDecimalBits()
    {
        var services = new Services();
        services.AddConstructor();
        foreach (var value in new[] { 0m, -1.25m, decimal.MaxValue, new decimal(0, 0, 0, true, 28) })
        {
            var rewritten = Assert.IsType<BoundObjectCreationExpression>(DecimalContract.Rewrite(services, services.Literal(value)));
            var values = rewritten.Arguments.Cast<BoundLiteralExpression>().Select(a => a.Value).ToArray();
            var reconstructed = new decimal((int)values[0]!, (int)values[1]!, (int)values[2]!, (bool)values[3]!, (byte)values[4]!);
            Assert.Equal(decimal.GetBits(value), decimal.GetBits(reconstructed));
            Assert.Same(services.Constructor, rewritten.Constructor);
        }
    }

    [Fact]
    public void MissingConstructorAndUnrelatedValuesRemainUnrewritten()
    {
        var services = new Services();
        Assert.Null(DecimalContract.Rewrite(services, services.Literal(1m)));
        Assert.Null(DecimalContract.Rewrite(services, new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, services.GetSpecialType(SpecialType.System_Int32))));
    }

    [Fact]
    public void SmallIntegralConversionsWidenBeforeCallingDecimalContract()
    {
        foreach (var source in new[] { SpecialType.System_SByte, SpecialType.System_Byte, SpecialType.System_Int16, SpecialType.System_UInt16 })
        {
            var services = new Services();
            var method = services.AddMethod("op_Implicit", SpecialType.System_Int32);
            var input = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, services.GetSpecialType(source));
            var conversion = new BoundConversionExpression(input, services.GetSpecialType(SpecialType.System_Decimal), new Conversion(isImplicit: true, isNumeric: true));
            var rewritten = Assert.IsType<BoundInvocationExpression>(DecimalContract.Rewrite(services, conversion));
            Assert.Same(method, rewritten.Method);
            var widened = Assert.IsType<BoundConversionExpression>(Assert.Single(rewritten.Arguments));
            Assert.Same(input, widened.Expression);
            Assert.Same(services.GetSpecialType(SpecialType.System_Int32), widened.Type);
            Assert.Equal(1, services.Classifications);
        }
    }

    [Fact]
    public void ExactIntegralConversionPreservesOperandIdentity()
    {
        var services = new Services();
        var method = services.AddMethod("op_Implicit", SpecialType.System_Int64);
        var input = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42L, services.GetSpecialType(SpecialType.System_Int64));
        var conversion = new BoundConversionExpression(input, services.GetSpecialType(SpecialType.System_Decimal), new Conversion(isImplicit: true, isNumeric: true));
        var rewritten = Assert.IsType<BoundInvocationExpression>(DecimalContract.Rewrite(services, conversion));
        Assert.Same(method, rewritten.Method);
        Assert.Same(input, Assert.Single(rewritten.Arguments));
        Assert.Equal(0, services.Classifications);
    }


    [Fact]
    public void BinaryOperationsUseMatchingContractsAndPreserveOperandOrder()
    {
        var cases = new[] {
            (BinaryOperatorKind.Addition, "op_Addition", false),
            (BinaryOperatorKind.Subtraction, "op_Subtraction", false),
            (BinaryOperatorKind.Multiplication, "op_Multiply", false),
            (BinaryOperatorKind.Division, "op_Division", false),
            (BinaryOperatorKind.Modulo, "op_Modulus", false),
            (BinaryOperatorKind.Equality, "op_Equality", true),
            (BinaryOperatorKind.Inequality, "op_Inequality", true),
            (BinaryOperatorKind.GreaterThan, "op_GreaterThan", true),
            (BinaryOperatorKind.LessThan, "op_LessThan", true),
            (BinaryOperatorKind.GreaterThanOrEqual, "op_GreaterThanOrEqual", true),
            (BinaryOperatorKind.LessThanOrEqual, "op_LessThanOrEqual", true)
        };
        foreach (var (kind, name, comparison) in cases)
            foreach (var isChecked in new[] { false, true })
            {
                var services = new Services();
                var owner = services.GetSpecialType(SpecialType.System_Decimal);
                var result = services.GetSpecialType(comparison ? SpecialType.System_Boolean : SpecialType.System_Decimal);
                var method = services.AddMethod(name, SpecialType.System_Decimal, SpecialType.System_Decimal);
                Set(method, "get_ReturnType", result);
                var op = (BoundBinaryOperator)Activator.CreateInstance(typeof(BoundBinaryOperator),
                    System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.NonPublic, null,
                    new object?[] { kind | (isChecked ? BinaryOperatorKind.Checked : BinaryOperatorKind.None), owner, owner, result, null }, null)!;
                var left = services.Literal(1m);
                var right = services.Literal(2m);
                var rewritten = Assert.IsType<BoundInvocationExpression>(DecimalContract.Rewrite(services, new BoundBinaryExpression(left, op, right)));
                Assert.Same(method, rewritten.Method);
                Assert.Equal(new BoundExpression[] { left, right }, rewritten.Arguments);
                Assert.Same(result, rewritten.Type);
            }
    }

    [Fact]
    public void UnaryOperationsPreserveIdentityOrUseNegationContract()
    {
        foreach (var kind in new[] { BoundUnaryOperatorKind.UnaryPlus, BoundUnaryOperatorKind.UnaryMinus, BoundUnaryOperatorKind.CheckedUnaryMinus, BoundUnaryOperatorKind.BitwiseNot })
        {
            var services = new Services();
            var owner = services.GetSpecialType(SpecialType.System_Decimal);
            var method = services.AddMethod("op_UnaryNegation", SpecialType.System_Decimal);
            var op = (BoundUnaryOperator)Activator.CreateInstance(typeof(BoundUnaryOperator),
                System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.NonPublic, null,
                new object[] { kind, owner, owner }, null)!;
            var operand = services.Literal(-1m);
            var rewritten = DecimalContract.Rewrite(services, new BoundUnaryExpression(op, operand));
            if (kind == BoundUnaryOperatorKind.UnaryPlus) Assert.Same(operand, rewritten);
            else if (kind == BoundUnaryOperatorKind.BitwiseNot) Assert.Null(rewritten);
            else
            {
                var call = Assert.IsType<BoundInvocationExpression>(rewritten);
                Assert.Same(method, call.Method);
                Assert.Same(operand, Assert.Single(call.Arguments));
            }
        }
    }

    [Fact]
    public void OnlyConstantDecimalLocalsAreMaterialized()
    {
        var services = new Services();
        services.AddConstructor();
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", services.GetSpecialType(SpecialType.System_Decimal));
        Set(local, "get_IsConst", true);
        Set(local, "get_ConstantValue", -12.50m);
        var rewritten = Assert.IsType<BoundObjectCreationExpression>(DecimalContract.Rewrite(services, new BoundLocalAccess(local)));
        Assert.Same(services.Constructor, rewritten.Constructor);
        var values = rewritten.Arguments.Cast<BoundLiteralExpression>().Select(a => a.Value).ToArray();
        Assert.Equal(decimal.GetBits(-12.50m), decimal.GetBits(new decimal((int)values[0]!, (int)values[1]!, (int)values[2]!, (bool)values[3]!, (byte)values[4]!)));
        Set(local, "get_IsConst", false);
        Assert.Null(DecimalContract.Rewrite(services, new BoundLocalAccess(local)));
    }

    [Fact]
    public void MissingIneligibleAndUserDefinedConversionContractsAreNotRewritten()
    {
        var services = new Services();
        var input = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42L, services.GetSpecialType(SpecialType.System_Int64));
        var destination = services.GetSpecialType(SpecialType.System_Decimal);
        var conversion = new BoundConversionExpression(input, destination, new Conversion(isImplicit: true, isNumeric: true));
        Assert.Null(DecimalContract.Rewrite(services, conversion));
        var method = services.AddMethod("op_Implicit", SpecialType.System_Int64);
        Set(method, "get_DeclaredAccessibility", Accessibility.Private);
        Assert.Null(DecimalContract.Rewrite(services, conversion));
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_IsStatic", false);
        Assert.Null(DecimalContract.Rewrite(services, conversion));
        Set(method, "get_IsStatic", true);
        Set(method.Parameters[0], "get_RefKind", RefKind.Ref);
        Assert.Null(DecimalContract.Rewrite(services, conversion));
        Set(method.Parameters[0], "get_RefKind", RefKind.None);
        Assert.Null(DecimalContract.Rewrite(services, new BoundConversionExpression(input, destination,
            new Conversion(isImplicit: true, isNumeric: true, isUserDefined: true, methodSymbol: method))));
    }

    private sealed class Services : BinaryOperatorServices
    {
        private readonly Dictionary<SpecialType, NamedTypeSymbol> _types = [];
        public MethodSymbol? Constructor { get; private set; }
        public int Classifications { get; private set; }
        public TypeSymbol ErrorTypeSymbol => throw new InvalidOperationException();
        public bool HasRuntimeSelfContract => false;
        public TypeSymbol CreateNullableType(TypeSymbol type) => throw new InvalidOperationException();
        public MethodSymbol? ProjectRuntimeSelfOperator(TypeSymbol receiver, MethodSymbol method) => throw new InvalidOperationException();
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Assert.False(includeUserDefined);
            Assert.Equal(SpecialType.System_Int32, destination.SpecialType);
            Classifications++;
            return new Conversion(isImplicit: true, isNumeric: true);
        }
        public NamedTypeSymbol GetSpecialType(SpecialType type)
        {
            if (_types.TryGetValue(type, out var value)) return value;
            value = Make<NamedTypeSymbol>(SymbolKind.Type, type.ToString(), TypeKind.Struct);
            Set(value, "get_SpecialType", type);
            Set(value, "get_IsValueType", true);
            Set(value, "get_IsNullable", false);
            Set(value, "GetMembers", ImmutableArray<Symbol>.Empty);
            Set(value, "get_Constructors", ImmutableArray<MethodSymbol>.Empty);
            _types.Add(type, value);
            return value;
        }
        public BoundLiteralExpression Literal(decimal value) => new(BoundLiteralExpressionKind.NumericLiteral, value, GetSpecialType(SpecialType.System_Decimal));
        public void AddConstructor()
        {
            Constructor = Method(".ctor", false, SpecialType.System_Int32, SpecialType.System_Int32, SpecialType.System_Int32, SpecialType.System_Boolean, SpecialType.System_Byte);
            Set(GetSpecialType(SpecialType.System_Decimal), "get_Constructors", ImmutableArray.Create(Constructor));
        }
        public MethodSymbol AddMethod(string name, params SpecialType[] parameters)
        {
            var method = Method(name, true, parameters);
            Set(GetSpecialType(SpecialType.System_Decimal), "GetMembers", ImmutableArray.Create<Symbol>(method));
            return method;
        }
        private MethodSymbol Method(string name, bool isStatic, params SpecialType[] parameters)
        {
            var owner = GetSpecialType(SpecialType.System_Decimal);
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_IsStatic", isStatic);
            Set(method, "get_DeclaredAccessibility", Accessibility.Public);
            Set(method, "get_Arity", 0);
            Set(method, "get_ReturnType", owner);
            Set(method, "get_ContainingType", owner);
            Set(method, "get_Parameters", parameters.Select((type, i) =>
            {
                var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "p" + i);
                Set(parameter, "get_Type", GetSpecialType(type));
                Set(parameter, "get_RefKind", RefKind.None);
                return parameter;
            }).ToImmutableArray());
            return method;
        }
    }
}
