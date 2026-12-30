using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearOperatorsTests
{
    private struct Emitter(bool accept) : LinearOperatorEmitter
    {
        public NamedTypeSymbol? GraphemeOwner => null;
        public List<(BoundExpression Expression, bool Boundary)> Visits { get; } = [];
        public bool? Jump { get; private set; }

        public bool OperatorValue(BoundExpression expression, bool boundary)
        {
            Visits.Add((expression, boundary));
            return accept;
        }

        public bool NumericOperand(BoundExpression expression, TypeSymbol expected, bool boundary)
        {
            Assert.Same(expression.Type, expected);
            return OperatorValue(expression, boundary);
        }

        public bool LogicalBranch(BoundExpression expression, int target, bool jumpIfTrue, SyntaxNode syntax, bool boundary)
        {
            Jump = jumpIfTrue;
            return OperatorValue(expression, boundary);
        }

        public bool RejectOperator(string detail, SyntaxNode syntax) => throw new InvalidOperationException(detail);
    }

    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("value");
    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");
    private readonly BinaryOperatorServices services = Make<BinaryOperatorServices>(SymbolKind.Assembly, "Context");

    public LinearOperatorsTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_EnumUnderlyingType", null);
        Set(integer, "get_IsNullable", false);
        Set(services, "GetSpecialType", integer);
        Set(services, "get_HasRuntimeSelfContract", false);
    }

    private static LinearOperators Operators(bool multiply = true)
    {
        var target = new EmissionCapabilities([], multiply ? [LinearInstructionKind.CheckedMultiply] : [LinearInstructionKind.CheckedSubtract],
            [EmissionDeclarationKind.Enum]);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        return new(types, new LinearBodyMembers(Make<MethodSymbol>(SymbolKind.Method, "Run"), types), new(), new(target));
    }

    [Theory]
    [InlineData(true, true, true)]
    [InlineData(true, false, false)]
    [InlineData(false, true, false)]
    public void CheckedNegationPassesOnlyAnEmptyStackToOperand(bool boundary, bool multiply, bool expected)
    {
        Assert.True(BoundUnaryOperator.TryLookup(services, SyntaxKind.MinusToken, integer, out var op));
        var unary = new BoundUnaryExpression(op.WithCheckedNegation(), new BoundDefaultValueExpression(integer));
        var emitter = new Emitter(true);
        Assert.True(Operators(multiply).Unary(ref emitter, unary, syntax, boundary));
        Assert.Equal((unary.Operand, expected), Assert.Single(emitter.Visits));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ArithmeticPreservesOrderAndStopsOnFailure(bool boundary)
    {
        Assert.True(BoundBinaryOperator.TryLookup(services, SyntaxKind.PlusToken, integer, integer, out var op));
        var binary = new BoundBinaryExpression(new BoundDefaultValueExpression(integer), op, new BoundDefaultValueExpression(integer));
        var emitter = new Emitter(true);
        Assert.True(Operators().Binary(ref emitter, binary, syntax, boundary));
        Assert.Collection(emitter.Visits,
            first => Assert.Equal((binary.Left, boundary), first),
            second => Assert.Equal((binary.Right, false), second));
        var failed = new Emitter(false);
        Assert.False(Operators().Binary(ref failed, binary, syntax, boundary));
        Assert.Equal((binary.Left, boundary), Assert.Single(failed.Visits));
    }

    [Theory]
    [InlineData(SyntaxKind.LessThanOrEqualsToken)]
    [InlineData(SyntaxKind.NotEqualsToken)]
    [InlineData(SyntaxKind.BarToken)]
    public void EnumOperandsInheritOnlyTheInitialBoundary(SyntaxKind token)
    {
        var choice = Make<NamedTypeSymbol>(SymbolKind.Type, "Choice", TypeKind.Enum);
        Set(choice, "get_EnumUnderlyingType", integer);
        Assert.True(BoundBinaryOperator.TryCreateEnumLikeOperator(services, token, choice, choice, out var op));
        var binary = new BoundBinaryExpression(new BoundDefaultValueExpression(choice), op, new BoundDefaultValueExpression(choice));
        var emitter = new Emitter(true);
        Assert.True(Operators().Binary(ref emitter, binary, syntax, true));
        Assert.Collection(emitter.Visits,
            first => Assert.Equal((binary.Left, true), first),
            second => Assert.Equal((binary.Right, false), second));
    }

    [Theory]
    [InlineData(SyntaxKind.AmpersandAmpersandToken, false)]
    [InlineData(SyntaxKind.BarBarToken, true)]
    public void LogicalOperatorsBranchOnTheWholeCondition(SyntaxKind token, bool jump)
    {
        var boolean = Named("Core", "System.Boolean");
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(boolean, "get_EnumUnderlyingType", null);
        Set(boolean, "get_IsNullable", false);
        Set(services, "GetSpecialType", boolean);
        Assert.True(BoundBinaryOperator.TryLookup(services, token, boolean, boolean, out var op));
        var binary = new BoundBinaryExpression(new BoundDefaultValueExpression(boolean), op, new BoundDefaultValueExpression(boolean));
        var emitter = new Emitter(true);
        Assert.True(Operators().Binary(ref emitter, binary, syntax, true));
        Assert.Equal(jump, emitter.Jump);
        Assert.Same(binary, Assert.Single(emitter.Visits).Expression);
    }
}
