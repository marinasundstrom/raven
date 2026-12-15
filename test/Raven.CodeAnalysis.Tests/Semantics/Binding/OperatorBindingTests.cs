using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class OperatorBindingTests : CompilationTestBase
{
    [Theory]
    [InlineData("byte", "right", true)]
    [InlineData("short", "right", true)]
    [InlineData("long", "right", false)]
    [InlineData("long", "(int)right", true)]
    public void OperatorUsage_RequiresImplicitOperandConversion(string operandType, string operand, bool valid)
    {
        var source = $$"""
class Number {
    static func +(left: Number, right: int) -> Number { return left }
}
func Combine(left: Number, right: {{operandType}}) -> Number {
    return left + {{operand}}
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        if (valid)
            Assert.Empty(errors);
        else
            Assert.Contains(errors, d => d.Id == "RAV0024");
    }

    [Fact]
    public void OperatorDeclaration_BindsUserDefinedOperatorSymbol()
    {
        var source = """
class Number
{
    static func +(left: Number, right: Number) -> Number { return left }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<OperatorDeclarationSyntax>().Single();

        var symbol = Assert.IsType<SourceMethodSymbol>(model.GetDeclaredSymbol(declaration));

        Assert.Equal(MethodKind.UserDefinedOperator, symbol.MethodKind);
        Assert.Equal("op_Addition", symbol.Name);
        Assert.True(symbol.IsStatic);
        Assert.Equal(2, symbol.Parameters.Length);
        Assert.Same(symbol.ContainingType, symbol.ReturnType);

        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void OperatorDeclaration_MissingStatic_ReportsDiagnostic()
    {
        var source = """
class Number
{
    func +(left: Number, right: Number) -> Number { return left }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();

        Assert.Contains(
            compilation.GetDiagnostics(),
            d => d.Descriptor == CompilerDiagnostics.OperatorMustBeStatic);
    }

    [Fact]
    public void OperatorDeclaration_InvalidParameterCount_ReportsDiagnostic()
    {
        var source = """
class Counter
{
    static func ++(left: Counter, right: Counter) -> Counter { return left }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();

        Assert.Contains(
            compilation.GetDiagnostics(),
            d => d.Descriptor == CompilerDiagnostics.OperatorParameterCountInvalid);
    }

    [Theory]
    [InlineData("left + right", "op_Addition")]
    [InlineData("1 + right", "op_Addition")]
    [InlineData("-left", "op_UnaryNegation")]
    public void ExtensionOperator_BindsUserDefinedOperator(string usage, string expected)
    {
        var source = $$"""
            class Number { }

            extension NumberOps for Number {
                static func +(left: Number, right: Number) -> Number => left
                static func +(left: int, right: Number) -> Number => right
                static func -(value: Number) -> Number => value
            }

            func Combine(left: Number, right: Number) -> Number {
                return {{usage}}
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var expression = tree.GetRoot().DescendantNodes().OfType<ExpressionSyntax>()
            .Single(node => node is InfixOperatorExpressionSyntax or PrefixOperatorExpressionSyntax);
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(expression).Symbol);
        Assert.Equal(MethodKind.UserDefinedOperator, symbol.MethodKind);
        Assert.Equal(expected, symbol.Name);
        Assert.Equal("NumberOps", symbol.ContainingType!.Name);
    }

    [Fact]
    public void OperatorUsage_BinaryExpressionBindsUserDefinedOperator()
    {
        var source = """
class Number
{
    static func +(left: Number, right: Number) -> Number { return left }
}

let a = Number()
let b = Number()
let c = a + b
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var expression = tree.GetRoot().DescendantNodes().OfType<InfixOperatorExpressionSyntax>().Single();

        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(expression).Symbol);

        Assert.Equal(MethodKind.UserDefinedOperator, symbol.MethodKind);
        Assert.Equal("op_Addition", symbol.Name);
    }

    [Fact]
    public void OperatorUsage_UnaryExpressionBindsUserDefinedOperator()
    {
        var source = """
class Number
{
    static func -(value: Number) -> Number { return value }
}

let a = Number()
let b = -a
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var expression = tree.GetRoot().DescendantNodes().OfType<PrefixOperatorExpressionSyntax>().Single();

        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(expression).Symbol);

        Assert.Equal(MethodKind.UserDefinedOperator, symbol.MethodKind);
        Assert.Equal("op_UnaryNegation", symbol.Name);
    }

    [Theory]
    [InlineData("sbyte")]
    [InlineData("byte")]
    [InlineData("short")]
    [InlineData("ushort")]
    [InlineData("char")]
    public void OperatorUsage_BitwiseNotPromotesSmallIntegralOperandToInt(string typeName)
    {
        var source = $$"""
func Invert(value: {{typeName}}) -> int {
    return ~value
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var expression = tree.GetRoot().DescendantNodes().OfType<PrefixOperatorExpressionSyntax>().Single();

        Assert.DoesNotContain(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(expression).Type?.SpecialType);
    }

    [Theory]
    [InlineData("left & right")]
    [InlineData("left | right")]
    [InlineData("left ^ right")]
    public void OperatorUsage_BitwiseSmallIntegralOperandsUseNumericPromotion(string expressionText)
    {
        var source = $$"""
func Combine(left: byte, right: byte) -> int {
    return {{expressionText}}
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var expression = tree.GetRoot().DescendantNodes().OfType<InfixOperatorExpressionSyntax>().Single();

        Assert.DoesNotContain(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(expression).Type?.SpecialType);
        Assert.Null(model.GetSymbolInfo(expression).Symbol);
    }

    [Fact]
    public void OperatorDeclaration_BitwiseOperatorsBindExpectedMetadataNames()
    {
        var source = """
class Bits
{
    static func ~(value: Bits) -> Bits { return value }
    static func <<(left: Bits, right: int) -> Bits { return left }
    static func >>(left: Bits, right: int) -> Bits { return left }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var operators = tree.GetRoot().DescendantNodes().OfType<OperatorDeclarationSyntax>().ToArray();

        Assert.Equal(3, operators.Length);

        var symbols = operators
            .Select(op => Assert.IsType<SourceMethodSymbol>(model.GetDeclaredSymbol(op)))
            .ToArray();

        Assert.Contains(symbols, symbol => symbol.Name == "op_OnesComplement");
        Assert.Contains(symbols, symbol => symbol.Name == "op_LeftShift");
        Assert.Contains(symbols, symbol => symbol.Name == "op_RightShift");
    }

    [Fact]
    public void OperatorUsage_NullableMixedEquality_BindsWithoutOperatorDiagnostic()
    {
        var source = """
class Number
{
    static func ==(left: Number, right: Number) -> bool { return true }
    static func !=(left: Number, right: Number) -> bool { return false }
}

let a: Number? = null
let b = Number()
let eq = a == b
let ne = a != b
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var expressions = tree.GetRoot().DescendantNodes().OfType<InfixOperatorExpressionSyntax>().ToArray();

        Assert.Equal(2, expressions.Length);
        Assert.All(expressions, expression => Assert.Equal(SpecialType.System_Boolean, model.GetTypeInfo(expression).Type?.SpecialType));
        Assert.DoesNotContain(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.OperatorCannotBeAppliedToOperandsOfTypes);
    }

    [Fact]
    public void FuncStyleOperatorDeclaration_BindsUserDefinedOperatorSymbol()
    {
        var source = """
class Number
{
    static func +(left: Number, right: Number) -> Number { return left }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<OperatorDeclarationSyntax>().Single();

        var symbol = Assert.IsType<SourceMethodSymbol>(model.GetDeclaredSymbol(declaration));

        Assert.Equal(MethodKind.UserDefinedOperator, symbol.MethodKind);
        Assert.Equal("op_Addition", symbol.Name);
        Assert.True(symbol.IsStatic);
    }

    [Theory]
    [InlineData("x != null", false)]
    [InlineData("null != x", false)]
    [InlineData("x == null", true)]
    [InlineData("null == x", true)]
    public void NullCheck_WithUserDefinedEquality_DoesNotRefineNullableStorage(string condition, bool dereferenceInElse)
    {
        var guardedDereference = dereferenceInElse
            ? $"if {condition} {{ }} else {{ x.Ping() }}"
            : $"if {condition} {{ x.Ping() }}";
        var source = $$"""
class Number
{
    func Ping() -> unit { }

    static func ==(left: Number?, right: Number?) -> bool { return true }
    static func !=(left: Number?, right: Number?) -> bool { return false }
}

class C
{
    func Run() -> unit
    {
        let x: Number? = null
        {{guardedDereference}}
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, diagnostic => diagnostic.Descriptor == CompilerDiagnostics.NullableValueMemberAccess);
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Descriptor == CompilerDiagnostics.OperatorCannotBeAppliedToOperandsOfTypes);
    }
}
