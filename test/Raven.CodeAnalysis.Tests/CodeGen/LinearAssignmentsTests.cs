using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearAssignmentsTests
{
    private struct Emitter(bool acceptReceiver) : LinearAssignmentEmitter
    {
        public List<BoundExpression?> Visits { get; } = [];
        public TypeSymbol? Expected { get; private set; }
        public bool Boundary { get; private set; }
        public string? Error { get; private set; }
        public BoundNode? Location { get; private set; }

        public bool AssignedValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary)
        {
            Visits.Add(expression);
            Expected = expected;
            Boundary = atStatementBoundary;
            return true;
        }

        public bool AssignmentReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax)
        {
            Visits.Add(receiver);
            return acceptReceiver;
        }

        public bool AssignmentPropertyReceiver(BoundExpression? receiver, MethodSymbol setter, SyntaxNode syntax) =>
            throw new InvalidOperationException();

        public bool AssignmentIndexer(BoundIndexerAccessExpression access, MethodSymbol setter) =>
            throw new InvalidOperationException();

        public bool AssignmentAddress(BoundExpression reference)
        {
            Visits.Add(reference);
            return acceptReceiver;
        }

        public SyntaxNode AssignmentSyntax(BoundNode node)
        {
            Location = node;
            return SyntaxFactory.IdentifierName("value");
        }

        public bool RejectAssignment(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }
    }

    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");
    private readonly FieldSymbol member = Make<FieldSymbol>(SymbolKind.Field, "Value");
    private readonly LinearBodyLocals locals = new();
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("value");
    private readonly LinearAssignments assignments;

    public LinearAssignmentsTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        Set(member, "get_IsStatic", false);
        Set(member, "get_Type", integer);
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32, EmissionPrimitiveType.String],
            Enum.GetValues<LinearInstructionKind>(), allowsStaticFields: true);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        assignments = new(source, types, new LinearBodyMembers(source, types), locals, new LinearBodyBuilder(target));
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void FieldReceiverPrecedesValueAndControlsSpilling(bool reference, bool accept)
    {
        var owner = Named("App", "Container");
        Set(owner, "get_Arity", 0);
        Set(owner, "get_IsReferenceType", reference);
        Set(owner, "get_IsNullable", false);
        Set(owner, "get_SpecialType", reference ? SpecialType.System_String : SpecialType.System_Int32);
        Set(member, "get_ContainingType", owner);
        var receiver = new BoundDefaultValueExpression(owner);
        var value = new BoundDefaultValueExpression(integer);
        var emitter = new Emitter(accept);
        Assert.Equal(accept, assignments.Field(ref emitter, receiver, member, value, syntax, true));
        Assert.Equal<BoundExpression?>(accept ? [receiver, value] : [receiver], emitter.Visits);
        Assert.Same(accept ? integer : null, emitter.Expected);
        Assert.Equal(accept && reference, emitter.Boundary);
        Assert.Equal(accept && reference ? 2 : 0, locals.ToImmutable().Length);
    }

    [Fact]
    public void MissingInstanceOwnerFailsBeforeEvaluation()
    {
        var emitter = new Emitter(true);
        Assert.False(assignments.Field(ref emitter, null, member, new BoundDefaultValueExpression(integer), syntax, true));
        Assert.Equal("unsupported instance field assignment", emitter.Error);
        Assert.Empty(emitter.Visits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IndirectWriteEvaluatesAddressBeforeValue(bool accept)
    {
        var address = new BoundDefaultValueExpression(integer);
        var value = new BoundDefaultValueExpression(integer);
        var write = new BoundByRefAssignmentExpression(address, integer, value, Named("Core", "Unit"));
        var emitter = new Emitter(accept);
        Assert.Equal(accept, assignments.Indirect(ref emitter, write, syntax, atStatementBoundary: true));
        Assert.Equal<BoundExpression?>(accept ? [address, value] : [address], emitter.Visits);
        Assert.False(emitter.Boundary);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void IndirectExitRequiresAnEmptyStackAndSupportedStorage(bool boundary, bool references)
    {
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32],
            Enum.GetValues<LinearInstructionKind>(), allowsManagedReferences: references);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var stores = new LinearAssignments(source, types, new LinearBodyMembers(source, types), locals, new LinearBodyBuilder(target));
        var address = new BoundDefaultValueExpression(integer);
        var value = new BoundReturnExpression(new BoundDefaultValueExpression(integer), integer);
        var write = new BoundByRefAssignmentExpression(address, integer, value, Named("Core", "Unit"));
        var emitter = new Emitter(true);

        var accepted = stores.Indirect(ref emitter, write, syntax, boundary);

        Assert.Equal(!boundary || references, accepted);
        Assert.Equal<BoundExpression?>(accepted ? [address, value] : [address], emitter.Visits);
        Assert.Equal(boundary && references, emitter.Boundary);
        Assert.Equal(accepted ? null : "unsupported managed reference storage", emitter.Error);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void LocalWriteRequiresAnExistingBinding(bool bound)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", integer);
        if (bound)
            locals.Bind(local, locals.Reserve(new(Primitive: EmissionPrimitiveType.Int32)));
        var value = new BoundDefaultValueExpression(integer);
        var write = new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), value, Named("Core", "Unit"));
        var statement = new BoundAssignmentStatement(write);
        var emitter = new Emitter(true);
        Assert.Equal(bound, assignments.Local(ref emitter, write, statement, true));
        Assert.Same(bound ? (BoundNode)write : statement, emitter.Location);
        Assert.Equal(bound ? null : "undeclared local", emitter.Error);
        Assert.Equal(bound, emitter.Boundary);
        Assert.Equal(bound ? 1 : 0, emitter.Visits.Count);
    }
}
