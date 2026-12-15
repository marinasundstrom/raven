using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class CompoundOperatorBindingTests
{
    [Theory]
    [InlineData(SyntaxKind.PlusEqualsToken, SyntaxKind.PlusToken)]
    [InlineData(SyntaxKind.MinusEqualsToken, SyntaxKind.MinusToken)]
    [InlineData(SyntaxKind.StarEqualsToken, SyntaxKind.StarToken)]
    [InlineData(SyntaxKind.SlashEqualsToken, SyntaxKind.SlashToken)]
    [InlineData(SyntaxKind.PercentEqualsToken, SyntaxKind.PercentToken)]
    [InlineData(SyntaxKind.LessThanLessThanEqualsToken, SyntaxKind.LessThanLessThanToken)]
    [InlineData(SyntaxKind.GreaterThanGreaterThanEqualsToken, SyntaxKind.GreaterThanGreaterThanToken)]
    [InlineData(SyntaxKind.GreaterThanGreaterThanGreaterThanEqualsToken, SyntaxKind.GreaterThanGreaterThanGreaterThanToken)]
    [InlineData(SyntaxKind.AmpersandEqualsToken, SyntaxKind.AmpersandToken)]
    [InlineData(SyntaxKind.BarEqualsToken, SyntaxKind.BarToken)]
    [InlineData(SyntaxKind.CaretEqualsToken, SyntaxKind.CaretToken)]
    [InlineData(SyntaxKind.QuestionQuestionEqualsToken, SyntaxKind.QuestionQuestionToken)]
    [InlineData(SyntaxKind.EqualsToken, null)]
    public void AssignmentSelectsBinaryOperator(SyntaxKind token, SyntaxKind? expected) =>
        Assert.Equal(expected, CompoundOperatorBinding.BinaryKind(token));

    [Theory]
    [InlineData(SpecialType.None, SyntaxKind.PlusToken, false)]
    [InlineData(SpecialType.System_String, SyntaxKind.PlusToken, false)]
    [InlineData(SpecialType.System_DateTime, SyntaxKind.PlusToken, false)]
    [InlineData(SpecialType.System_Int32, SyntaxKind.LessThanLessThanToken, false)]
    [InlineData(SpecialType.System_Int32, SyntaxKind.GreaterThanGreaterThanToken, false)]
    [InlineData(SpecialType.System_Int32, SyntaxKind.GreaterThanGreaterThanGreaterThanToken, false)]
    [InlineData(SpecialType.System_Int32, SyntaxKind.PlusToken, true)]
    public void BinaryBindingReceivesOriginalOrPreparedOperand(SpecialType type, SyntaxKind kind, bool prepare)
    {
        var host = new Services();
        var target = host.Types.GetSpecialType(type);
        var result = host.Bind(target, kind);
        Assert.Same(prepare ? host.Prepared : host.Right, host.Operand);
        Assert.Same(host.Result, result);
        Assert.Same(target, host.Destination);
        Assert.Equal(prepare ? 1 : 0, host.Preparations);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void PromotedByteResultUsesLexicalOverflowMode(bool check)
    {
        var host = new Services { Check = check };
        var target = host.Types.GetSpecialType(SpecialType.System_Byte);
        var integer = host.Types.GetSpecialType(SpecialType.System_Int32);
        Assert.True(BoundBinaryOperator.TryLookup(host.Types, SyntaxKind.PlusToken, integer, integer, out var op));
        host.Result = new BoundBinaryExpression(host.Right, op, host.Right);
        var converted = Assert.IsType<BoundConversionExpression>(host.Bind(target, SyntaxKind.PlusToken));
        Assert.Same(target, converted.Type);
        Assert.Same(host.Result, converted.Expression);
        Assert.Equal(check, converted.IsChecked);
        Assert.True(converted.Conversion.IsNumeric);
        Assert.Null(host.Destination);
    }

    [Fact]
    public void NullCoalescingOnlyPreparesTheConditionalValue()
    {
        var host = new Services();
        var target = Named("A", "Container");
        Set(target, "get_IsReferenceType", true);
        Assert.Same(host.Prepared, host.Bind(target, SyntaxKind.QuestionQuestionToken));
        Assert.Null(host.Operand);
        Assert.Null(host.Destination);
    }

    [Fact]
    public void InitializerSubstitutionPreservesBoundOperationAndReplacesOnlyItsInputs()
    {
        var host = new Services();
        var type = host.Types.GetSpecialType(SpecialType.System_Int32);
        var marker = new BoundTypeExpression(type);
        var instance = new BoundTypeExpression(type);
        var field = Make<FieldSymbol>(SymbolKind.Field, "x");
        Set(field, "get_Type", type);
        Assert.True(BoundBinaryOperator.TryLookup(host.Types, SyntaxKind.PlusToken, type, type, out var op));
        var binary = new BoundBinaryExpression(new BoundMemberAccessExpression(marker, field), op, host.Right);
        var operation = new InitializerOperation(marker, host.Right, binary);
        var value = Assert.IsType<BoundBinaryExpression>(operation.Apply(instance, host.Prepared));
        Assert.Same(instance, Assert.IsType<BoundMemberAccessExpression>(value.Left).Receiver);
        Assert.Same(op, value.Operator);
        Assert.Same(host.Prepared, value.Right);
        Assert.Same(host.Right, binary.Right);
    }

    private sealed class Services : CompoundOperatorServices
    {
        public BoundOperatorExpressionContractTests.Services Types { get; } = new();
        public bool Check { get; init; }
        public BoundExpression Right { get; } = new BoundTypeExpression(Named("A", "Operand"));
        public BoundExpression Prepared { get; } = new BoundTypeExpression(Named("A", "Prepared"));
        public BoundExpression Result { get; set; } = new BoundTypeExpression(Named("A", "Result"));
        public BoundExpression? Operand { get; private set; }
        public TypeSymbol? Destination { get; private set; }
        public int Preparations { get; private set; }
        public TypeSymbol ErrorType => throw new InvalidOperationException();

        public BoundExpression Bind(TypeSymbol target, SyntaxKind kind)
        {
            var syntax = SyntaxTree.ParseText("x += y").GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>().Last();
            return CompoundOperatorBinding.Bind(this, new DiagnosticBag(), new BoundTypeExpression(target), Right, target, kind, syntax);
        }

        public bool Checked(SyntaxNode? syntax) => Check;

        public BoundExpression Prepare(BoundExpression right, TypeSymbol target, ExpressionSyntax syntax)
        {
            Preparations++;
            return Prepared;
        }

        public BoundExpression Binary(SyntaxKind kind, BoundExpression left, BoundExpression right, ExpressionSyntax syntax)
        {
            Operand = right;
            return Result;
        }

        public Conversion Classify(TypeSymbol source, TypeSymbol target) => new(isNumeric: true);

        public BoundExpression ConvertResult(BoundExpression value, TypeSymbol target, ExpressionSyntax syntax)
        {
            Destination = target;
            return value;
        }
    }
}
