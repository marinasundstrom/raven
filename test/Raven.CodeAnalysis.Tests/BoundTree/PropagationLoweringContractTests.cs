using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class PropagationLoweringContractTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void OperandIsEvaluatedOnceAndBothAccessorsUseTheSameCarrier(bool capture, bool extension)
    {
        var carrier = Named("Lib", "Carrier");
        Set(carrier, "get_IsValueType", !extension);
        var value = Named("Lib", "Value");
        Set(value, "get_IsValueType", true);
        var operand = Local("operand", carrier);
        var output = Local("output", value);
        var residual = Local("residual", value);
        var initializer = new BoundDefaultValueExpression(carrier);
        var result = new BoundDefaultValueExpression(value);
        var success = Accessor("TryGetOutput", value, extension);
        var failure = Accessor("TryGetResidual", value, extension);
        var handler = capture ? new BoundCatchClause(value, null, null, null, new BoundBlockStatement([])) : null;
        var block = PropagationLowering.Failure(operand, residual, failure, result, value);
        var statements = PropagationLowering.Build(operand, initializer, output, success, block, value, handler);
        var walker = new Observer(initializer);
        foreach (var statement in statements)
            walker.VisitStatement(statement);

        Assert.Equal(1, walker.Evaluations);
        Assert.Same(handler, walker.HandlerAtEvaluation);
        Assert.Same(result, Assert.Single(walker.Returns));
        Assert.Equal("Invalid propagation carrier", Assert.Single(walker.Failures));
        Assert.Collection(walker.Calls, call => Check(call, success, output), call => Check(call, failure, residual));

        void Check(BoundInvocationExpression call, MethodSymbol method, BoundLocalAccess storage)
        {
            Assert.Same(method, call.Method);
            Assert.Same(extension ? null : operand, call.Receiver);
            Assert.Same(extension ? operand : null, call.ExtensionReceiver);
            Assert.Equal(!extension, call.RequiresReceiverAddress);
            Assert.Same(storage, Assert.IsType<BoundAddressOfExpression>(Assert.Single(call.Arguments)).Storage);
        }
    }

    private sealed class Observer(BoundExpression initializer) : BoundTreeWalker
    {
        private BoundCatchClause? _handler;
        public BoundCatchClause? HandlerAtEvaluation { get; private set; }
        public int Evaluations { get; private set; }
        public List<BoundInvocationExpression> Calls { get; } = [];
        public List<BoundExpression?> Returns { get; } = [];
        public List<string?> Failures { get; } = [];

        public override void VisitTryStatement(BoundTryStatement node)
        {
            _handler = Assert.Single(node.CatchClauses);
            base.VisitTryStatement(node);
            _handler = null;
        }

        public override void VisitDefaultValueExpression(BoundDefaultValueExpression node)
        {
            if (ReferenceEquals(initializer, node))
            {
                Evaluations++;
                HandlerAtEvaluation = _handler;
            }
        }

        public override void VisitInvocationExpression(BoundInvocationExpression node) => Calls.Add(node);

        public override void VisitReturnStatement(BoundReturnStatement node) => Returns.Add(node.Expression);

        public override void VisitThrowStatement(BoundThrowStatement node) => Failures.Add(node.CompilerFailure);
    }

    private static BoundLocalAccess Local(string name, TypeSymbol type)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, name);
        Set(local, "get_Type", type);
        return new BoundLocalAccess(local);
    }

    private static MethodSymbol Accessor(string name, TypeSymbol type, bool extension)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_ReturnType", type);
        Set(method, "get_IsExtensionMethod", extension);
        return method;
    }
}
