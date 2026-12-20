using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearOperandLoweringTests
{
    private struct Emitter(bool accept) : LinearOperandEmitter
    {
        public int Visits { get; private set; }
        public BoundExpression? Expression { get; private set; }
        public TypeSymbol? Expected { get; private set; }
        public bool Boundary { get; private set; }
        public string? Error { get; private set; }

        public SyntaxNode OperandSyntax(BoundExpression expression) => SyntaxFactory.IdentifierName("value");

        public bool OperandValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary)
        {
            Visits++;
            Expression = expression;
            Expected = expected;
            Boundary = atStatementBoundary;
            return accept;
        }

        public bool RejectOperand(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }
    }

    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");
    private readonly LinearBodyLocals locals = new();
    private readonly LinearOperandLowering operands;

    public LinearOperandLoweringTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>());
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        operands = new(types, locals, new LinearBodyBuilder(target), Make<IntrinsicTypeServices>(SymbolKind.Assembly, "Core"));
    }

    [Fact]
    public void UntypedOperatorOperandFailsBeforeEvaluation()
    {
        var emitter = new Emitter(true);
        Assert.False(operands.Binary(ref emitter, new BoundEmptyCollectionExpression(), integer, false));
        Assert.Equal("operator operand requires a type", emitter.Error);
        Assert.Equal(0, emitter.Visits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SpillReservesStorageOnlyAfterSuccessfulEvaluation(bool success)
    {
        var expression = new BoundDefaultValueExpression(integer);
        var emitter = new Emitter(success);
        var storage = new EmissionType(Primitive: EmissionPrimitiveType.Int32);
        locals.Reserve(storage);
        Assert.Equal(success, operands.Spill(ref emitter, expression, integer, out var slot));
        Assert.Equal(success ? 1 : 0, slot);
        Assert.Equal(success ? 2 : 1, locals.Reserve(storage));
        Assert.Equal(1, emitter.Visits);
        Assert.Same(expression, emitter.Expression);
        Assert.Same(integer, emitter.Expected);
        Assert.True(emitter.Boundary);
    }

    [Theory]
    [InlineData(true, true, true)]
    [InlineData(true, true, false)]
    [InlineData(true, false, true)]
    [InlineData(false, true, true)]
    public void TupleAssignmentChecksStorageBeforeEvaluatingValue(bool mutable, bool success, bool boundary)
    {
        var member = Make<FieldSymbol>(SymbolKind.Field, "Item1");
        Set(member, "get_Type", integer);
        var tuple = Make<TupleTypeSymbol>(SymbolKind.Type, "Tuple", TypeKind.Tuple);
        Set(tuple, "get_TupleElements", ImmutableArray.Create(member, Make<FieldSymbol>(SymbolKind.Field, "Item2")));
        var local = Make<LocalSymbol>(SymbolKind.Local, "pair");
        Set(local, "get_Type", tuple);
        Set(local, "get_IsMutable", mutable);
        locals.Bind(local, locals.Reserve(new(Nominal: tuple)));
        var value = new BoundDefaultValueExpression(integer);
        var assignment = new BoundFieldAssignmentExpression(new BoundLocalAccess(local), member, value, integer);
        var emitter = new Emitter(success);
        Assert.Equal(mutable && success, operands.AssignTuple(ref emitter, assignment, boundary));
        Assert.Equal(mutable ? 1 : 0, emitter.Visits);
        Assert.Equal(mutable && success ? 2 : 1, locals.Reserve(new(Primitive: EmissionPrimitiveType.Int32)));
        if (mutable)
        {
            Assert.Same(value, emitter.Expression);
            Assert.Same(integer, emitter.Expected);
            Assert.Equal(boundary, emitter.Boundary);
        }
        else
            Assert.Equal("unsupported structural tuple storage", emitter.Error);
    }
}
