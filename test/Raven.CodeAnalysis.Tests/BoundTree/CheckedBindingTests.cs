using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class CheckedBindingTests
{
    [Theory]
    [InlineData("let x = 1", false, false)]
    [InlineData("let x = 1", true, true)]
    [InlineData("let x = checked(1)", false, true)]
    [InlineData("unchecked { let x = 1 }", true, false)]
    [InlineData("checked { let x = unchecked(1) }", true, false)]
    [InlineData("unchecked { let x = checked(1) }", false, true)]
    [InlineData("checked { func F() -> int => 1 }", false, false)]
    [InlineData("unchecked { func F() -> int => 1 }", true, true)]
    [InlineData("let f = checked(() => 1)", false, false)]
    [InlineData("let f = unchecked(() => 1)", true, true)]
    public void ClosestScopeWinsUntilFunctionBoundary(string source, bool fallback, bool expected) =>
        Assert.Equal(expected, CheckedBinding.IsCheckedContext(Literal(source), fallback));

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void WrapperForwardsTargetAndPreservesOperandOrError(bool error)
    {
        var host = new Services();
        var syntax = Assert.IsType<CheckedExpressionSyntax>(Literal("let x = checked(1)").Parent);
        host.Input = error ? new BoundErrorExpression(host.ErrorType) : new BoundTypeExpression(host.Integer);
        var result = CheckedBinding.Bind(host, syntax);
        Assert.Same(host.Integer, host.SeenTarget);
        Assert.Same(syntax.Expression, host.SeenSyntax);
        Assert.Same(host.Input, error ? result : Assert.IsType<BoundParenthesizedExpression>(result).Expression);
    }

    [Theory]
    [InlineData(SyntaxKind.PlusToken, true)]
    [InlineData(SyntaxKind.MinusToken, true)]
    [InlineData(SyntaxKind.StarToken, true)]
    [InlineData(SyntaxKind.SlashToken, false)]
    [InlineData(SyntaxKind.LessThanLessThanToken, false)]
    public void OnlyOverflowSensitiveBuiltinsAreMarked(SyntaxKind kind, bool expected)
    {
        var host = new Services();
        var op = host.Binary(kind, 1, 1).Operator;
        Assert.Same(op, CheckedBinding.Binary(op, Literal("let x = unchecked(1)")));
        var selected = CheckedBinding.Binary(op, Literal("let x = checked(1)"));
        Assert.Equal(expected, (selected.OperatorKind & BinaryOperatorKind.Checked) != 0);
        Assert.Same(op.ResultType, selected.ResultType);
    }

    [Fact]
    public void OnlySignedNegationUsesCheckedUnaryOperator()
    {
        var host = new Services();
        var syntax = Literal("checked { let x = 1 }");
        Assert.True(BoundUnaryOperator.TryLookup(host.Types, SyntaxKind.MinusToken, host.Integer, out var minus));
        Assert.True(BoundUnaryOperator.TryLookup(host.Types, SyntaxKind.PlusToken, host.Integer, out var plus));
        Assert.Equal(BoundUnaryOperatorKind.CheckedUnaryMinus, CheckedBinding.Unary(minus, syntax).OperatorKind);
        Assert.Same(plus, CheckedBinding.Unary(plus, syntax));
    }

    [Theory]
    [InlineData(SyntaxKind.PlusToken, 1, "RAV0374")]
    [InlineData(SyntaxKind.SlashToken, 0, "RAV0375")]
    public void InvalidConstantDoesNotFallBackToLiteral(SyntaxKind kind, int right, string diagnostic)
    {
        var host = new Services();
        var expression = host.Binary(kind, int.MaxValue, right);
        var syntax = Literal("let x = 1");
        var diagnostics = new DiagnosticBag();
        Assert.False(CheckedBinding.TryEvaluateConstant(host, expression, syntax, out _));
        var error = Assert.IsType<BoundErrorExpression>(CheckedBinding.Validate(host, diagnostics, expression, syntax));
        Assert.Same(host.ErrorType, error.Type);
        Assert.Equal(diagnostic, Assert.Single(diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void NestedConstantUsesItsOwnSyntaxBeforeTheDefault()
    {
        var host = new Services { Source = Literal("let x = unchecked(1)") };
        var syntax = Literal("let x = checked(1)");
        var expression = host.Binary(SyntaxKind.PlusToken, int.MaxValue, 1);
        Assert.True(CheckedBinding.TryEvaluateConstant(host, expression, syntax, out var value));
        Assert.Equal(int.MinValue, Assert.IsType<int>(value));
        var diagnostics = new DiagnosticBag();
        Assert.Same(expression, CheckedBinding.Validate(host, diagnostics, expression, syntax));
        Assert.True(diagnostics.IsEmpty);
    }

    [Fact]
    public void UnresolvedConstantCanUseSourceLiteral()
    {
        var host = new Services();
        Assert.True(CheckedBinding.TryEvaluateConstant(host, new BoundTypeExpression(host.Integer),
            Literal("let x = 1"), out var value));
        Assert.Equal(1, Assert.IsType<int>(value));
    }

    private static LiteralExpressionSyntax Literal(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
    }

    private sealed class Services : CheckedBindingServices
    {
        public BoundOperatorExpressionContractTests.Services Types { get; } = new();
        public TypeSymbol Integer => Types.GetSpecialType(SpecialType.System_Int32);
        public TypeSymbol ErrorType { get; } = Named("A", "Error");
        public SyntaxNode? Source { get; init; }
        public BoundExpression? Input { get; set; }
        public TypeSymbol? SeenTarget { get; private set; }
        public ExpressionSyntax? SeenSyntax { get; private set; }

        public SyntaxNode? SyntaxFor(BoundExpression expression) => Source;
        public TypeSymbol? Target(CheckedExpressionSyntax syntax) => Integer;

        public BoundExpression Operand(ExpressionSyntax syntax, TypeSymbol? target)
        {
            SeenTarget = target;
            SeenSyntax = syntax;
            return Input!;
        }

        public BoundBinaryExpression Binary(SyntaxKind kind, int left, int right)
        {
            Assert.True(BoundBinaryOperator.TryLookup(Types, kind, Integer, Integer, out var op));
            return new BoundBinaryExpression(new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, left, Integer),
                op, new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, right, Integer));
        }
    }
}
