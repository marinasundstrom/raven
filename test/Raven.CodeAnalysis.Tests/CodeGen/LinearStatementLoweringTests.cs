using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearStatementLoweringTests
{
    private struct Emitter(BoundExpression? stop, bool console = false) : LinearStatementEmitter
    {
        public List<BoundExpression> Visits { get; } = [];
        public bool Boundary { get; private set; }
        public bool MaterializeUnit { get; private set; }
        public TypeSymbol? Expected { get; private set; }
        public string? Error { get; private set; }

        public bool StatementValue(BoundExpression expression, TypeSymbol? expected, bool boundary, bool materializeUnit)
        {
            Visits.Add(expression);
            Boundary = boundary;
            Expected = expected;
            MaterializeUnit = materializeUnit;
            return expression != stop;
        }

        public bool StatementBranch(BoundExpression condition, int target, bool jumpIfTrue, SyntaxNode syntax, bool boundary)
        {
            Assert.False(jumpIfTrue);
            Visits.Add(condition);
            Boundary = boundary;
            return condition != stop;
        }

        public bool PermitsConsoleWrite(BoundInvocationExpression call) => console;

        public BoundNode? Location { get; private set; }

        public SyntaxNode StatementSyntax(BoundNode node)
        {
            Location = node;
            return SyntaxFactory.IdentifierName("value");
        }

        public bool RejectStatement(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }

        public bool AssignedValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary) =>
            StatementValue(expression, expected, atStatementBoundary, true);

        public bool LocalInitializer(BoundExpression expression, TypeSymbol expected, bool atStatementBoundary) =>
            StatementValue(expression, expected, atStatementBoundary, true);

        public bool PatternValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary, bool materializeUnit) =>
            StatementValue(expression, expected, atStatementBoundary, materializeUnit);

        public SyntaxNode AssignmentSyntax(BoundNode node) => StatementSyntax(node);
        public SyntaxNode LocalSyntax(BoundNode node) => StatementSyntax(node);
        public bool RejectAssignment(string detail, SyntaxNode syntax) => RejectStatement(detail, syntax);
        public bool RejectBinding(string detail, SyntaxNode syntax) => RejectStatement(detail, syntax);
        public bool RejectLocal(string detail, SyntaxNode syntax) => RejectStatement(detail, syntax);

        public bool AssignmentReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) => throw new InvalidOperationException();
        public bool AssignmentPropertyReceiver(BoundExpression? receiver, MethodSymbol setter, SyntaxNode syntax) => throw new InvalidOperationException();
        public bool AssignmentIndexer(BoundIndexerAccessExpression access, MethodSymbol setter) => throw new InvalidOperationException();
        public bool AssignmentAddress(BoundExpression reference) => throw new InvalidOperationException();
        public bool HoistedReceiver(NamedTypeSymbol owner, SyntaxNode syntax) => throw new InvalidOperationException();
        public Conversion PatternConversion(TypeSymbol input, TypeSymbol target) => throw new InvalidOperationException();
        public bool StatementArray(BoundArrayAssignmentExpression assignment, SyntaxNode syntax, bool boundary) => throw new InvalidOperationException();
        public bool StatementTuple(BoundFieldAssignmentExpression assignment, bool boundary) => throw new InvalidOperationException();
    }

    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");
    private readonly MethodSymbol source = Make<MethodSymbol>(SymbolKind.Method, "Run");
    private readonly LinearStatementLowering statements;

    public LinearStatementLoweringTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        Set(integer, "get_IsValueType", true);
        Set(source, "get_ReturnType", integer);
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>());
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        var builder = new LinearBodyBuilder(target);
        var members = new LinearBodyMembers(source, types);
        var locals = new LinearBodyLocals();
        statements = new(source, types, builder, new(source, types, locals, builder),
            new(source, types, members, locals, builder),
            new(source, types, members, new LinearPatternBindings(types, locals, builder), builder));
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void ConditionalVisitsBothReturnSitesUnlessLoweringFails(bool success, bool boundary)
    {
        var condition = new BoundDefaultValueExpression(Named("Core", "System.Boolean"));
        var first = new BoundDefaultValueExpression(integer);
        var second = new BoundDefaultValueExpression(integer);
        var body = new BoundIfStatement(condition, new BoundReturnStatement(first), new BoundReturnStatement(second));
        var emitter = new Emitter(success ? null : first);
        Assert.Equal(success, statements.Lower(ref emitter, body, boundary));
        Assert.Equal<BoundExpression>(success ? [condition, first, second] : [condition, first], emitter.Visits);
        Assert.Same(integer, emitter.Expected);
        Assert.Equal(boundary, emitter.Boundary);
        Assert.True(emitter.MaterializeUnit);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DeclarationAndAssignmentShareBindingsAcrossStatementForms(bool wrapped)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "item");
        Set(local, "get_Type", integer);
        var initial = new BoundDefaultValueExpression(integer);
        var value = new BoundDefaultValueExpression(integer);
        var write = new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), value, Named("Core", "Unit"));
        BoundStatement assignment = wrapped ? new BoundExpressionStatement(write) : new BoundAssignmentStatement(write);
        var body = new BoundBlockStatement([new BoundLocalDeclarationStatement([new(local, initial)]), assignment]);
        var emitter = new Emitter(null);
        Assert.True(statements.Lower(ref emitter, body, true), emitter.Error);
        Assert.Equal<BoundExpression>([initial, value], emitter.Visits);
        Assert.Same(integer, emitter.Expected);
        Assert.True(emitter.Boundary);
    }

    [Theory]
    [InlineData(true, 1)]
    [InlineData(true, 2)]
    [InlineData(false, 1)]
    public void OnlyPermittedSingleArgumentWritesUseConsolePath(bool console, int count)
    {
        var argument = new BoundDefaultValueExpression(integer);
        var call = new BoundInvocationExpression(source, Enumerable.Repeat<BoundExpression>(argument, count).ToArray());
        var emitter = new Emitter(null, console);
        Assert.True(statements.Lower(ref emitter, new BoundExpressionStatement(call), true), emitter.Error);
        var direct = console && count == 1;
        Assert.Same(direct ? (BoundExpression)argument : call, Assert.Single(emitter.Visits));
        Assert.Equal(!direct, emitter.Boundary);
        Assert.Equal(direct, emitter.MaterializeUnit);
    }

    [Fact]
    public void UntypedExpressionFailsAtItsStatementBeforeEvaluation()
    {
        var statement = new BoundExpressionStatement(new BoundEmptyCollectionExpression());
        var emitter = new Emitter(null);
        Assert.False(statements.Lower(ref emitter, statement, true));
        Assert.Same(statement, emitter.Location);
        Assert.Contains(nameof(BoundEmptyCollectionExpression), emitter.Error);
        Assert.Empty(emitter.Visits);
    }
}
