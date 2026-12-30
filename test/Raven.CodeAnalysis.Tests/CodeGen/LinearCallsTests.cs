using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearCallsTests
{
    private struct Emitter(BoundExpression? stop = null) : LinearCallEmitter
    {
        public List<(BoundExpression Expression, bool Boundary)> Visits { get; } = [];
        public string? Error { get; private set; }

        public SyntaxNode OperandSyntax(BoundExpression expression) => SyntaxFactory.IdentifierName("value");

        public bool OperandValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary)
        {
            Visits.Add((expression, atStatementBoundary));
            return expression != stop;
        }

        public bool RejectOperand(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }

        public bool CallReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) =>
            throw new InvalidOperationException();

        public bool ConstrainedReceiver(BoundExpression receiver, SyntaxNode syntax) => throw new InvalidOperationException();

        public bool CallReference(BoundExpression expression) => throw new InvalidOperationException();

        public List<BoundExpression> Spills { get; } = [];

        public bool SpillArgument(BoundExpression expression, TypeSymbol type, out int slot)
        {
            Assert.Same(type, expression.Type);
            slot = Spills.Count;
            Spills.Add(expression);
            return expression != stop;
        }
    }

    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("value");
    private readonly LinearCalls calls;
    private readonly StructuralFunctionTypeSymbol function;

    public LinearCallsTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        Set(integer, "get_IsValueType", true);
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>(),
            allowsFunctionValues: true, allowsImportedFunctionValues: true);
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        calls = new(source, types, new LinearBodyMembers(source, types), new LinearBodyBuilder(target));
        function = new([integer, integer], [RefKind.None, RefKind.None], integer, Named("Core", "System.Object"));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FunctionVisitsReceiverThenArgumentsFromOneEnumeration(bool boundary)
    {
        var receiver = new BoundDefaultValueExpression(function);
        var first = new BoundDefaultValueExpression(integer);
        var second = new BoundDefaultValueExpression(integer);
        var enumerations = 0;
        IEnumerable<BoundExpression> Arguments()
        {
            Assert.Equal(1, ++enumerations);
            yield return first;
            yield return second;
        }

        var call = new BoundInvocationExpression(function.InvokeMethod, Arguments(), receiver);
        var emitter = new Emitter(null);
        Assert.True(calls.Invoke(ref emitter, call, syntax, boundary), emitter.Error);
        Assert.Collection(emitter.Visits,
            entry => Assert.Equal(((BoundExpression)receiver, boundary), entry),
            entry => Assert.Equal(((BoundExpression)first, false), entry),
            entry => Assert.Equal(((BoundExpression)second, false), entry));
    }

    [Fact]
    public void InvalidArityRejectsBeforeEvaluatingReceiver()
    {
        var call = new BoundInvocationExpression(function.InvokeMethod, [], new BoundDefaultValueExpression(function));
        var emitter = new Emitter(null);
        Assert.False(calls.Invoke(ref emitter, call, syntax, true));
        Assert.Equal("function argument count mismatch", emitter.Error);
        Assert.Empty(emitter.Visits);
    }

    [Fact]
    public void FailedArgumentStopsFurtherEvaluation()
    {
        var first = new BoundDefaultValueExpression(integer);
        var call = new BoundInvocationExpression(function.InvokeMethod, [first, new BoundDefaultValueExpression(integer)],
            new BoundDefaultValueExpression(function));
        var emitter = new Emitter(first);
        Assert.False(calls.Invoke(ref emitter, call, syntax, true));
        Assert.Equal(2, emitter.Visits.Count);
        Assert.Same(first, emitter.Visits[1].Expression);
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void StaticCallsSpillOnlyForLaterValueBlocks(bool firstBlock, bool spill)
    {
        var method = new SourceMethodSymbol("Combine", integer, [], function, null, null, [], []);
        method.SetParameters([
            new SourceParameterSymbol("a", integer, method, null, null, [], []),
            new SourceParameterSymbol("b", integer, method, null, null, [], [])
        ]);
        var value = new BoundDefaultValueExpression(integer);
        var block = new BoundBlockExpression([new BoundExpressionStatement(value)], integer);
        BoundExpression first = firstBlock ? block : value;
        BoundExpression last = firstBlock ? value : block;
        var call = new BoundInvocationExpression(method, [first, last]);
        var emitter = new Emitter(null);
        Assert.True(calls.Invoke(ref emitter, call, syntax, true), emitter.Error);
        if (spill)
        {
            Assert.Empty(emitter.Visits);
            Assert.Collection(emitter.Spills, item => Assert.Same(first, item), item => Assert.Same(last, item));
        }
        else
        {
            Assert.Empty(emitter.Spills);
            Assert.Collection(emitter.Visits,
                entry => Assert.Equal((first, true), entry),
                entry => Assert.Equal((last, false), entry));
        }
    }

    [Fact]
    public void ImportedFunctionCanBeItsOwnDefinition()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(method, "get_OriginalDefinition", null);
        Set(method, "get_IsStatic", true);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        var group = new BoundMethodGroupExpression(null, [method], function, selectedMethod: method);
        var emitter = new Emitter(null);
        Assert.True(calls.Bind(ref emitter, new BoundDelegateCreationExpression(group, function), syntax), emitter.Error);
        Assert.Empty(emitter.Visits);
    }

    [Theory]
    [InlineData(false, RefKind.None, true)]
    [InlineData(true, RefKind.None, false)]
    [InlineData(false, RefKind.Ref, false)]
    [InlineData(false, RefKind.Out, false)]
    public void OnlyImmutableByValueParametersCanBeCaptured(bool mutable, RefKind kind, bool expected)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_IsMutable", mutable);
        Set(parameter, "get_RefKind", kind);
        Set(parameter, "get_Type", integer);
        var captured = calls.Capture(parameter);
        if (expected)
            Assert.Same(parameter, Assert.IsType<BoundParameterAccess>(captured).Parameter);
        else
            Assert.Null(captured);
    }

    [Fact]
    public void LocalCaptureKeepsTheOriginalImmutableSymbol()
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", integer);
        Set(local, "get_IsMutable", false);
        Assert.Same(local, Assert.IsType<BoundLocalAccess>(calls.Capture(local)).Local);
        Set(local, "get_IsMutable", true);
        Assert.Null(calls.Capture(local));
    }
}
