using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearPatternAssignmentsTests
{
    private struct Emitter(bool accept) : LinearPatternAssignmentEmitter
    {
        public BoundExpression? Expression { get; private set; }
        public TypeSymbol? Expected { get; private set; }
        public bool Boundary { get; private set; }
        public bool MaterializeUnit { get; private set; }
        public string? Error { get; private set; }

        public bool PatternValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary, bool materializeUnit)
        {
            Assert.Null(Expression);
            Expression = expression;
            Expected = expected;
            Boundary = atStatementBoundary;
            MaterializeUnit = materializeUnit;
            return accept;
        }

        public Conversion PatternConversion(TypeSymbol input, TypeSymbol target) =>
            new(isImplicit: true, isReference: true);

        public bool HoistedReceiver(NamedTypeSymbol owner, SyntaxNode syntax) => throw new InvalidOperationException();

        public bool RejectBinding(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }
    }

    private readonly LinearBodyLocals locals = new();
    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("value");
    private readonly LinearPatternAssignments assignments;

    public LinearPatternAssignmentsTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>());
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        var builder = new LinearBodyBuilder(target);
        assignments = new(source, types, new LinearBodyMembers(source, types), new LinearPatternBindings(types, locals, builder), builder);
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void DeclarationBindsOnlyAfterSuccessfulEvaluation(bool success, bool boundary)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", integer);
        var declaration = new BoundDeclarationPattern(integer, new BoundSingleVariableDesignator(local));
        var value = new BoundDefaultValueExpression(integer);
        var emitter = new Emitter(success);
        Assert.Equal(success, assignments.Declare(ref emitter, declaration, value, syntax, boundary));
        Assert.Same(value, emitter.Expression);
        Assert.Same(integer, emitter.Expected);
        Assert.Equal(boundary, emitter.Boundary);
        Assert.Equal(success, locals.TryGetSlot(local, out _));
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void DeconstructionPreservesReceiverBoundaryAndStopsBeforeOutputs(bool boundary, bool convert)
    {
        var input = Named("App", "Derived");
        var target = convert ? Named("App", "Base") : input;
        var method = Make<MethodSymbol>(SymbolKind.Method, "Deconstruct");
        var pattern = new BoundDeconstructPattern(input, target, null, method, []);
        var value = new BoundDefaultValueExpression(input);
        var emitter = new Emitter(false);
        Assert.False(assignments.Deconstruct(ref emitter, pattern, value, syntax, boundary));
        Assert.Equal(boundary, emitter.Boundary);
        Assert.True(emitter.MaterializeUnit);
        if (convert)
            Assert.Same(value, Assert.IsType<BoundConversionExpression>(emitter.Expression).Expression);
        else
            Assert.Same(value, emitter.Expression);
        Assert.Null(emitter.Error);
        Assert.Empty(locals.ToImmutable());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DiscardPreservesBoundaryWithoutMaterializingUnit(bool boundary)
    {
        var emitter = new Emitter(true);
        var value = new BoundDefaultValueExpression(integer);
        Assert.True(assignments.Discard(ref emitter, new BoundUnitExpression(Named("Core", "Unit")), syntax, boundary));
        Assert.Null(emitter.Expression);
        Assert.True(assignments.Discard(ref emitter, value, syntax, boundary));
        Assert.Same(value, emitter.Expression);
        Assert.Equal(boundary, emitter.Boundary);
        Assert.False(emitter.MaterializeUnit);
    }
}
