using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearLocalDeclarationsTests
{
    private struct Emitter(LinearBodyLocals locals, BoundExpression? stop = null, int existingSlots = 0) : LinearLocalEmitter
    {
        public List<BoundExpression> Visits { get; } = [];
        public BoundNode? Location { get; private set; }
        public string? Error { get; private set; }
        public bool Boundary { get; private set; }

        public SyntaxNode LocalSyntax(BoundNode node)
        {
            Location = node;
            return SyntaxFactory.IdentifierName("value");
        }

        public bool LocalInitializer(BoundExpression expression, TypeSymbol expected, bool atStatementBoundary)
        {
            Assert.Same(expected, expression.Type);
            Assert.Equal(existingSlots + Visits.Count, locals.ToImmutable().Length);
            if (expression is BoundLocalAccess access)
                Assert.True(locals.TryGetSlot(access.Local, out _));
            Visits.Add(expression);
            Boundary = atStatementBoundary;
            return expression != stop;
        }

        public bool RejectLocal(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }
    }

    private readonly LinearBodyLocals locals = new();
    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");

    public LinearLocalDeclarationsTests() => Set(integer, "get_SpecialType", SpecialType.System_Int32);

    private LinearLocalDeclarations Declarations(bool managed = false, bool allowInteger = true)
    {
        var target = new EmissionCapabilities(allowInteger ? [EmissionPrimitiveType.Int32] : [],
            [LinearInstructionKind.StoreLocal], allowsManagedReferences: managed);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        return new(Make<MethodSymbol>(SymbolKind.Method, "Run"), types, locals, new LinearBodyBuilder(target));
    }

    private LocalSymbol Local(string name)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, name);
        Set(local, "get_Type", integer);
        return local;
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void DeclaratorsSeeOnlyEarlierSuccessfulBindings(bool success, bool boundary)
    {
        var first = Local("first");
        var second = Local("second");
        var last = Local("last");
        var initial = new BoundDefaultValueExpression(integer);
        var next = new BoundLocalAccess(first);
        var final = new BoundLocalAccess(second);
        var declaration = new BoundLocalDeclarationStatement([new(first, initial), new(second, next), new(last, final)]);
        var emitter = new Emitter(locals, success ? null : next);
        Assert.Equal(success, Declarations().Lower(ref emitter, declaration, boundary));
        Assert.Equal(boundary, emitter.Boundary);
        Assert.Equal<BoundExpression>(success ? [initial, next, final] : [initial, next], emitter.Visits);
        Assert.True(locals.TryGetSlot(first, out var slot));
        Assert.Equal(0, slot);
        Assert.Equal(success, locals.TryGetSlot(second, out _));
        Assert.Equal(success, locals.TryGetSlot(last, out _));
        Assert.Equal(success ? 3 : 1, locals.ToImmutable().Length);
        Assert.All(locals.ToImmutable(), storage => Assert.Equal(EmissionPrimitiveType.Int32, storage.Primitive));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MissingInitializerRequiresManagedStorage(bool managed)
    {
        var variable = new BoundVariableDeclarator(Local("value"), null);
        var emitter = new Emitter(locals);
        Assert.Equal(managed, Declarations(managed).Lower(ref emitter, new([variable]), true));
        Assert.Equal(managed, locals.TryGetSlot(variable.Local, out _));
        Assert.Empty(emitter.Visits);
        Assert.Equal(managed ? null : "only initialized value locals", emitter.Error);
    }

    [Theory]
    [InlineData(true, false, "using local")]
    [InlineData(false, true, "only initialized value locals")]
    [InlineData(false, false, "target does not support local type Int32")]
    public void UnsupportedDeclarationReportsItsSourceBeforeEvaluation(bool disposing, bool pinned, string error)
    {
        var variable = new BoundVariableDeclarator(Local("value"), new BoundDefaultValueExpression(integer),
            fixedPinnedLocal: pinned ? Local("pin") : null);
        var declaration = new BoundLocalDeclarationStatement([variable], disposing);
        var emitter = new Emitter(locals);
        Assert.False(Declarations(managed: true, allowInteger: false).Lower(ref emitter, declaration, true));
        Assert.Equal(error, emitter.Error);
        Assert.Same(disposing ? (BoundNode)declaration : variable, emitter.Location);
        Assert.Empty(emitter.Visits);
        Assert.Empty(locals.ToImmutable());
    }

    [Fact]
    public void IdentityCopyKeepsTheImportedCompositionProducer()
    {
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        Set(source, "get_IsStatic", true);
        Set(source, "get_IsGenericMethod", false);
        var producer = Make<MethodSymbol>(SymbolKind.Method, "Produce");
        var type = Make<StructuralUnionTypeSymbol>(SymbolKind.Type, "A | B");
        var original = Make<LocalSymbol>(SymbolKind.Local, "original");
        var copy = Make<LocalSymbol>(SymbolKind.Local, "copy");
        Set(original, "get_Type", type);
        Set(copy, "get_Type", type);
        locals.Bind(original, locals.Reserve(new(Composition: type, CompositionProducer: producer)));
        var identity = new BoundConversionExpression(new BoundLocalAccess(original), type,
            new Conversion(isImplicit: true, isIdentity: true));
        var target = new EmissionCapabilities([], [LinearInstructionKind.StoreLocal], allowsImportedCompositionCalls: true);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        var declarations = new LinearLocalDeclarations(source, types, locals, new LinearBodyBuilder(target));
        var emitter = new Emitter(locals, existingSlots: 1);

        Assert.True(declarations.Lower(ref emitter, new([new(copy, identity)]), true), emitter.Error);
        Assert.True(locals.TryGetSlot(copy, out var slot));
        Assert.Equal(1, slot);
        var storage = locals.ToImmutable()[slot];
        Assert.Same(type, storage.Composition);
        Assert.Same(producer, storage.CompositionProducer);
    }
}
