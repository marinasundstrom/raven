using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearTypeTestLoweringTests
{
    private struct Emitter(bool success) : LinearBranchEmitter, LinearOperandEmitter
    {
        public int Visits { get; private set; }
        public BoundExpression? Last { get; private set; }
        public bool Boundary { get; private set; }
        public string? Error { get; private set; }

        public SyntaxNode OperandSyntax(BoundExpression expression) => SyntaxFactory.IdentifierName("value");

        public bool OperandValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary)
        {
            Assert.Null(expected);
            return BranchValue(expression, atStatementBoundary);
        }

        public bool BranchValue(BoundExpression expression, bool atStatementBoundary)
        {
            Visits++;
            Last = expression;
            Boundary = atStatementBoundary;
            return success;
        }

        public bool BranchPattern(BoundIsPatternExpression test, int fail, SyntaxNode syntax, bool atStatementBoundary) =>
            BranchValue(test, atStatementBoundary);

        public bool RejectOperand(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }
    }

    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("item");
    private readonly NamedTypeSymbol text = Primitive(SpecialType.System_String);
    private readonly NamedTypeSymbol boolean = Primitive(SpecialType.System_Boolean);

    private static NamedTypeSymbol Primitive(SpecialType special)
    {
        var type = Named("Core", special.ToString());
        Set(type, "get_SpecialType", special);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsReferenceType", special == SpecialType.System_String);
        Set(type, "get_IsValueType", special != SpecialType.System_String);
        return type;
    }

    private static (LinearTypeTests Tests, LinearPatternReceiver Receiver) Lowering(bool cases, params LinearInstructionKind[] operations)
    {
        var target = new EmissionCapabilities([EmissionPrimitiveType.String], operations, allowsCasePatterns: cases);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        var builder = new LinearBodyBuilder(target);
        return (new(types, builder), new(types, new LinearBodyLocals(), builder));
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void SafeCastVisitsOperandOnceAndPropagatesFailure(bool boundary, bool success)
    {
        var (tests, receiver) = Lowering(false, LinearInstructionKind.TypeTest, LinearInstructionKind.ReferenceConvert);
        var cast = new BoundAsExpression(new BoundDefaultValueExpression(text), text, default);
        var emitter = new Emitter(success);
        Assert.Equal(success, tests.SafeCast(ref emitter, cast, receiver, syntax, boundary));
        Assert.Null(emitter.Error);
        Assert.Equal(1, emitter.Visits);
        Assert.Same(cast.Expression, emitter.Last);
        Assert.Equal(boundary, emitter.Boundary);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MissingCastCapabilityRejectsBeforeEvaluation(bool testOnly)
    {
        var (tests, receiver) = Lowering(false, testOnly ? LinearInstructionKind.TypeTest : LinearInstructionKind.ReferenceConvert);
        var cast = new BoundAsExpression(new BoundDefaultValueExpression(text), text, default);
        var emitter = new Emitter(true);
        Assert.False(tests.SafeCast(ref emitter, cast, receiver, syntax, true));
        Assert.Equal("lowered expression BoundAsExpression", emitter.Error);
        Assert.Equal(0, emitter.Visits);
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void DeclarationDiscardNeedsOnlyTypeTestWhileGeneralPatternsUseBranch(bool direct, bool success)
    {
        var (tests, receiver) = Lowering(!direct, LinearInstructionKind.TypeTest);
        BoundPattern pattern = direct
            ? new BoundDeclarationPattern(text, new BoundDiscardDesignator(text))
            : new BoundDiscardPattern(text);
        var test = new BoundIsPatternExpression(new BoundDefaultValueExpression(text), pattern, boolean);
        var emitter = new Emitter(success);
        Assert.Equal(success, tests.Pattern(ref emitter, test, receiver, syntax, true));
        Assert.Null(emitter.Error);
        Assert.Equal(1, emitter.Visits);
        Assert.Same(direct ? test.Expression : test, emitter.Last);
        Assert.True(emitter.Boundary);
    }

    [Fact]
    public void UnsupportedPatternRejectsBeforeEvaluation()
    {
        var (tests, receiver) = Lowering(false);
        var test = new BoundIsPatternExpression(new BoundDefaultValueExpression(text), new BoundDiscardPattern(text), boolean);
        var emitter = new Emitter(true);
        Assert.False(tests.Pattern(ref emitter, test, receiver, syntax, false));
        Assert.Equal("lowered expression BoundIsPatternExpression", emitter.Error);
        Assert.Equal(0, emitter.Visits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RuntimeTypeRequiresBothTokenSupportAndRuntimeContract(bool tokens)
    {
        var (tests, _) = Lowering(false, tokens ? [LinearInstructionKind.LoadTypeToken] : []);
        var expression = new BoundTypeOfExpression(text, Named("Core", "System.Type"));
        Set(expression.SystemType, "get_SpecialType", SpecialType.None);
        var emitter = new Emitter(true);
        Assert.False(tests.RuntimeType(ref emitter, expression, Compilation.Create("NoContract"), syntax));
        Assert.Equal("lowered expression BoundTypeOfExpression", emitter.Error);
        Assert.Equal(0, emitter.Visits);
    }
}
