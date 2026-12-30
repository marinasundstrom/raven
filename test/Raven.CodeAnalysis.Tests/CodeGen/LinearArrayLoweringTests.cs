using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearArrayLoweringTests
{
    private struct Emitter(BoundExpression? stop) : LinearArrayEmitter
    {
        public List<BoundExpression> Values { get; } = [];
        public TypeSymbol? Expected { get; private set; }
        public string? Error { get; private set; }
        public bool Spilled { get; private set; }

        public bool ArrayValue(BoundExpression expression, TypeSymbol? expected)
        {
            Values.Add(expression);
            Expected = expected;
            return expression != stop;
        }

        public bool ArrayIndexReceiver(BoundExpression index, SyntaxNode syntax) => ArrayValue(index, null);

        public bool SpillArrayValue(BoundExpression expression, TypeSymbol type, out int slot)
        {
            Spilled = true;
            slot = 2;
            return ArrayValue(expression, type);
        }

        public bool RejectArray(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }
    }

    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");
    private readonly ArrayTypeSymbol array = Make<ArrayTypeSymbol>(SymbolKind.Type, "int[]", TypeKind.Array);
    private readonly LinearBodyLocals locals = new();
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("items");
    private readonly LinearArrayLowering lowering;

    public LinearArrayLoweringTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        Set(integer, "get_IsReferenceType", false);
        Set(integer, "get_IsValueType", true);
        Set(array, "get_IsNullable", false);
        Set(array, "get_ElementType", integer);
        Set(array, "get_Rank", 1);
        Set(array, "get_FixedLength", null);
        var services = Make<IntrinsicTypeServices>(SymbolKind.Assembly, "Core");
        Set(services, "GetSpecialType", integer);
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32], [LinearInstructionKind.CheckedConvert],
            allowsArrays: true, allowsRangeEnumeration: true);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        var members = new LinearBodyMembers(Make<MethodSymbol>(SymbolKind.Method, "Read"), types);
        lowering = new(types, members, locals, new LinearBodyBuilder(target), services);
    }

    [Fact]
    public void LiteralStopsAtFailedElement()
    {
        var first = new BoundDefaultValueExpression(integer);
        var second = new BoundDefaultValueExpression(integer);
        var emitter = new Emitter(second);
        Assert.False(lowering.Literal(ref emitter, array, [first, second, first], syntax));
        Assert.Equal<BoundExpression>([first, second], emitter.Values);
        Assert.Same(integer, emitter.Expected);
    }

    [Fact]
    public void UntypedIndexIsRejectedBeforeEvaluatingReceiver()
    {
        var access = new BoundArrayAccessExpression(new BoundDefaultValueExpression(array), [new BoundEmptyCollectionExpression()], integer);
        var emitter = new Emitter(null);
        Assert.False(lowering.Read(ref emitter, access, syntax, false));
        Assert.Contains("Int32 or System.Index", emitter.Error);
        Assert.Empty(emitter.Values);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FromEndStoreEvaluatesOperandsOnceInOrder(bool boundary)
    {
        var receiver = new BoundDefaultValueExpression(array);
        var offset = new BoundDefaultValueExpression(integer);
        var index = new BoundIndexExpression(offset, true, Named("Core", "System.Index"));
        var access = new BoundArrayAccessExpression(receiver, [index], integer);
        var value = new BoundDefaultValueExpression(integer);
        var assignment = new BoundArrayAssignmentExpression(access, value, Named("Core", "Unit"));
        var emitter = new Emitter(null);
        Assert.True(lowering.Store(ref emitter, assignment, syntax, syntax, boundary));
        Assert.Equal<BoundExpression>([receiver, offset, value], emitter.Values);
        Assert.Equal(boundary, emitter.Spilled);
        Assert.Same(integer, emitter.Expected);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DynamicRangeUnbindsIterationLocalEvenOnSelectorFailure(bool success)
    {
        var index = Named("Core", "System.Index");
        var start = new BoundDefaultValueExpression(integer);
        var end = new BoundDefaultValueExpression(integer);
        var range = new BoundRangeExpression(new BoundIndexExpression(start, false, index),
            new BoundIndexExpression(end, false, index), Named("Core", "System.Range"), true);
        var iteration = Make<LocalSymbol>(SymbolKind.Local, "i");
        Set(iteration, "get_Type", integer);
        var selector = new BoundDefaultValueExpression(integer);
        var comprehension = new BoundCollectionComprehensionExpression(array, range, iteration, null, selector, integer);
        var emitter = new Emitter(success ? null : selector);
        Assert.Equal(success, lowering.Literal(ref emitter, array, [comprehension], syntax));
        Assert.Equal<BoundExpression>([start, end, selector], emitter.Values);
        Assert.False(locals.TryGetSlot(iteration, out _));
    }
}
