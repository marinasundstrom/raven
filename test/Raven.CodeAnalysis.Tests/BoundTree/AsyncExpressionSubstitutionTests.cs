using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncExpressionSubstitutionTests
{
    private readonly SourceMethodSymbol _method;
    private readonly SourceTypeParameterSymbol _parameter;
    private readonly SynthesizedAsyncStateMachineTypeSymbol _machine;
    private readonly TypeSymbol _mapped;
    private readonly NamedTypeSymbol _integer;

    public AsyncExpressionSubstitutionTests()
    {
        var services = StateMachinePortContractTests.Services(false);
        _integer = services.GetSpecialType(SpecialType.System_Int32);
        Set(_integer, "get_IsValueType", true);
        Set(_integer, "get_IsReferenceType", false);
        _method = new SourceMethodSymbol("Run", _integer, [], Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], isAsync: true);
        _parameter = new SourceTypeParameterSymbol("T", _method, null, null, [], [], 0,
            TypeParameterConstraintKind.None, [], VarianceKind.None);
        _method.SetTypeParameters([_parameter]);
        _machine = new SynthesizedAsyncStateMachineTypeSymbol(services, _method, "Machine");
        _mapped = Assert.Single(_machine.TypeParameters);
    }

    private SourceMethodSymbol CallTarget(TypeSymbol result, int extensionArity = 0)
    {
        var method = new SourceMethodSymbol("Read", result, [], _method, null, null, [], []);
        if (extensionArity > 0)
        {
            method.SetParameters(Enumerable.Range(0, extensionArity).Select(i =>
                new SourceParameterSymbol($"arg{i}", _integer, method, null, null, [], [])));
            method.MarkDeclaredInExtension();
        }
        return method;
    }

    private T Rewrite<T>(T node) where T : BoundExpression =>
        Assert.IsType<T>(new AsyncMethodExpressionSubstituter(_machine).Substitute(node));

    [Fact]
    public void CarrierPreservesPayloadIdentityAndMapsRuntimeMembers()
    {
        var local = new SourceLocalSymbol("value", _mapped, false, _method, null, null, [], []);
        var receiver = new BoundDefaultValueExpression(_mapped);
        var getter = CallTarget(_mapped);
        var node = new BoundCarrierConditionalAccessExpression(receiver, BoundCarrierKind.Optional, _mapped, local,
            new BoundLocalAccess(local), _mapped, optionSomeValueGetter: getter);
        var rewritten = Rewrite(node);
        Assert.Same(local, rewritten.PayloadLocal);
        Assert.Same(local, Assert.IsType<BoundLocalAccess>(rewritten.WhenPresent).Local);
        Assert.Same(_parameter, rewritten.Receiver.Type);
        Assert.Same(_parameter, rewritten.PayloadType);
        Assert.Same(_parameter, rewritten.ResultType);
        Assert.Same(_parameter, rewritten.OptionSomeValueGetter!.ReturnType);
    }

    [Fact]
    public void PropagationPreservesReasonWhenRequiredOperandChanges()
    {
        var operand = new BoundRequiredResultExpression(new BoundDefaultValueExpression(_mapped));
        var node = new BoundPropagateExpression(operand, _mapped, null, _integer, CallTarget(_integer),
            "Ok", "Error", false, BoundExpressionReason.TypeMismatch);
        var rewritten = Rewrite(node);
        Assert.Same(_parameter, rewritten.OkType);
        Assert.Same(_parameter, rewritten.Operand.Type);
        Assert.Null(rewritten.ErrorType);
        Assert.Equal(node.Reason, rewritten.Reason);
    }

    [Fact]
    public void GenericCallPreservesFlagsWhenTypeArgumentsChange()
    {
        var call = new BoundInvocationExpression(CallTarget(_mapped), [new BoundDefaultValueExpression(_mapped)],
            requiresReceiverAddress: true, isConditionallyOmitted: true);
        var rewritten = Rewrite(call);
        Assert.Same(_parameter, rewritten.Method.ReturnType);
        Assert.Same(_parameter, Assert.Single(rewritten.Arguments).Type);
        Assert.True(rewritten.RequiresReceiverAddress);
        Assert.True(rewritten.IsConditionallyOmitted);
    }

    [Fact]
    public void UnchangedOrdinaryCallReusesNode()
    {
        var call = new BoundInvocationExpression(CallTarget(_integer), new BoundExpression[] { new BoundDefaultValueExpression(_integer) });
        Assert.Same(call, Rewrite(call));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SharedReceiverIsNormalizedExactlyOnceEvenWhenSubstitutionReplacesIt(bool alreadyIncluded)
    {
        var receiver = new BoundDefaultValueExpression(_mapped);
        var call = new BoundInvocationExpression(CallTarget(_integer, 1), alreadyIncluded ? [receiver] : [], receiver, receiver);
        var rewritten = Rewrite(call);
        Assert.Null(rewritten.Receiver);
        Assert.Null(rewritten.ExtensionReceiver);
        Assert.Same(_parameter, Assert.Single(rewritten.Arguments).Type);
    }

    [Fact]
    public void ExplicitArgumentCanAlsoBeTheReceiver()
    {
        var value = new BoundDefaultValueExpression(_integer);
        var call = new BoundInvocationExpression(CallTarget(_integer, 2), [value], value, value);
        Assert.Equal<BoundExpression>([value, value], Rewrite(call).Arguments);
    }

    [Fact]
    public void ReceiverSharedByAllThreeSlotsIsVisitedOnlyOnce()
    {
        var receiver = new BoundDefaultValueExpression(_integer);
        var call = new BoundInvocationExpression(CallTarget(_integer, 1), [receiver], receiver, receiver);
        var visitor = new ReplacingVisitor();
        var result = AsyncMethodExpressionSubstituter.RewriteInvocation(visitor, call);
        Assert.Equal(1, visitor.Count);
        Assert.NotSame(receiver, Assert.Single(result.Arguments));
        Assert.Same(receiver, Assert.Single(call.Arguments));
    }

    private sealed class ReplacingVisitor : BoundTreeRewriter
    {
        internal int Count { get; private set; }

        public override BoundNode VisitDefaultValueExpression(BoundDefaultValueExpression node)
        {
            Count++;
            return new BoundDefaultValueExpression(node.Type!);
        }
    }

    [Fact]
    public void QualifiedExtensionUsesItsExplicitFirstArgument()
    {
        var value = new BoundDefaultValueExpression(_mapped);
        var call = new BoundInvocationExpression(CallTarget(_integer, 1), [value], new BoundTypeExpression(_integer));
        var rewritten = Rewrite(call);
        Assert.Null(rewritten.Receiver);
        Assert.Same(_parameter, Assert.Single(rewritten.Arguments).Type);
    }
}
