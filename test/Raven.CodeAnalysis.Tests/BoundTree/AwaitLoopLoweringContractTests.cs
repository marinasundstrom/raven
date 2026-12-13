using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AwaitLoopLoweringContractTests
{
    private sealed class Host : AwaitLoopLoweringServices
    {
        public TypeSymbol UnitType { get; } = Value("Unit");
        public TypeSymbol BooleanType { get; } = Value("Bool");
        public List<BoundExpression> Awaits { get; } = [];
        public List<TypeSymbol> Targets { get; } = [];

        private static NamedTypeSymbol Value(string name)
        {
            var type = Named("Core", name);
            Set(type, "get_IsValueType", true);
            return type;
        }

        public LocalSymbol Enumerator(TypeSymbol type)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, "iterator");
            Set(local, "get_Type", type);
            return local;
        }

        public bool IsCancellationToken(ParameterSymbol parameter) => parameter.Name == "token";

        public BoundExpression Await(BoundExpression operand)
        {
            Awaits.Add(operand);
            return operand;
        }

        public BoundExpression Convert(BoundExpression value, TypeSymbol type)
        {
            Targets.Add(type);
            return value;
        }
    }

    [Theory]
    [InlineData(true, true, true)]
    [InlineData(false, false, false)]
    [InlineData(true, false, false)]
    [InlineData(false, true, true)]
    public void AcquisitionAndCleanupSurroundTheLabeledLoop(bool extension, bool disposable, bool valueType)
    {
        var host = new Host();
        var cursor = Named("Core", "Cursor");
        Set(cursor, "get_IsValueType", valueType);
        var source = Named("Core", "Source");
        Set(source, "get_IsValueType", false);
        var collection = new BoundUnitExpression(source);
        var token = new BoundUnitExpression(host.UnitType);
        var factory = Method("GetAsyncEnumerator", source, cursor);
        Set(factory, "get_IsExtensionMethod", extension);
        Set(factory, "get_IsStatic", extension);
        var option = Make<ParameterSymbol>(SymbolKind.Parameter, "option");
        Set(option, "get_Type", host.UnitType);
        var parameters = ImmutableArray.Create(option, Make<ParameterSymbol>(SymbolKind.Parameter, "token"));
        if (extension)
            parameters = parameters.Insert(0, Make<ParameterSymbol>(SymbolKind.Parameter, "source"));
        Set(factory, "get_Parameters", parameters);
        var advance = Method("MoveNextAsync", cursor, host.BooleanType);
        var current = Method("Current", cursor, source);
        var dispose = disposable ? Method("DisposeAsync", cursor, host.UnitType) : null;
        var iteration = ForIterationInfo.ForAsync(source, factory, advance, current, dispose) with { CancellationToken = token };
        var item = host.Enumerator(source);
        var outer = Make<LabelSymbol>(SymbolKind.Label, "outer");
        var inner = Make<LabelSymbol>(SymbolKind.Label, "inner");
        var transfer = new BoundContinueStatement(outer);
        var node = new BoundLabeledStatement(outer, new BoundLabeledStatement(inner,
            new BoundForStatement(item, iteration, collection, transfer)));
        var result = Assert.IsType<BoundBlockStatement>(new AwaitLoopLowering(host).VisitStatement(node));
        var statements = result.Statements.ToArray();
        var iterator = Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(statements[1]).Declarators);
        var acquire = Assert.IsType<BoundInvocationExpression>(iterator.Initializer);
        Assert.Same(collection, extension ? acquire.ExtensionReceiver : acquire.Receiver);
        var arguments = acquire.Arguments.ToArray();
        Assert.Equal(parameters.Length, arguments.Length);
        if (extension)
            Assert.Same(collection, arguments[0]);
        Assert.IsType<BoundDefaultValueExpression>(arguments[^2]);
        Assert.Same(token, arguments[^1]);
        var loop = statements[^1];
        Assert.Equal(disposable ? 2 : 1, host.Awaits.Count);
        if (disposable)
        {
            var lifetime = Assert.IsType<BoundTryStatement>(loop);
            var cleanup = Assert.IsType<BoundExpressionStatement>(Assert.Single(lifetime.FinallyBlock!.Statements));
            Assert.Same(host.Awaits[1], cleanup.Expression);
            CheckReceiver(cleanup.Expression, dispose!);
            loop = lifetime.TryBlock;
        }
        var first = Assert.IsType<BoundLabeledStatement>(Assert.Single(Assert.IsType<BoundBlockStatement>(loop).Statements));
        Assert.Same(outer, first.Label);
        var second = Assert.IsType<BoundLabeledStatement>(first.Statement);
        Assert.Same(inner, second.Label);
        var expanded = Assert.IsType<BoundWhileStatement>(second.Statement);
        Assert.Same(host.Awaits[0], expanded.Condition);
        CheckReceiver(expanded.Condition, advance);
        var body = Assert.IsType<BoundBlockStatement>(expanded.Body).Statements.ToArray();
        var assignment = Assert.IsType<BoundLocalAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(body[0]).Expression);
        Assert.Same(item, assignment.Local);
        CheckReceiver(assignment.Right, current);
        Assert.Same(transfer, body[1]);
        Assert.Same(host.BooleanType, host.Targets[0]);
        Assert.Same(source, host.Targets[1]);

        void CheckReceiver(BoundExpression expression, MethodSymbol method)
        {
            var call = Assert.IsType<BoundInvocationExpression>(expression);
            Assert.Same(method, call.Method);
            Assert.Same(iterator.Local, Assert.IsType<BoundLocalAccess>(call.Receiver).Local);
            Assert.Equal(valueType, call.RequiresReceiverAddress);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ForwardedCancellationReplacesOnlyItsFactoryDefault(bool forward)
    {
        var host = new Host();
        var type = Named("Core", "Cursor");
        Set(type, "get_IsValueType", false);
        var factory = Method("GetAsyncEnumerator", type, type);
        Set(factory, "get_Parameters", ImmutableArray.Create(
            Make<ParameterSymbol>(SymbolKind.Parameter, "option"),
            Make<ParameterSymbol>(SymbolKind.Parameter, "token")));
        var option = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 41, type);
        var fallback = new BoundDefaultValueExpression(host.UnitType);
        var token = forward ? new BoundUnitExpression(host.UnitType) : null;
        var iteration = ForIterationInfo.ForAsync(type, factory, Method("MoveNextAsync", type, host.BooleanType),
            Method("Current", type, type), factoryArguments: [option, fallback]) with
        { CancellationToken = token };
        var loop = new BoundForStatement(null, iteration, new BoundUnitExpression(type), new BoundBreakStatement());
        var result = Assert.IsType<BoundBlockStatement>(new AwaitLoopLowering(host).VisitStatement(loop));
        var iterator = Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(result.Statements.First()).Declarators);
        var arguments = Assert.IsType<BoundInvocationExpression>(iterator.Initializer).Arguments.ToArray();
        Assert.Same(option, arguments[0]);
        Assert.Same(forward ? token : fallback, arguments[1]);
        Assert.Same(fallback, iteration.FactoryArguments[1]);
    }

    [Fact]
    public void ParameterlessAcquisitionAndDiscardSkipCurrent()
    {
        var host = new Host();
        var type = Named("Core", "Cursor");
        Set(type, "get_IsValueType", false);
        var iteration = ForIterationInfo.ForAsync(type, Method("GetAsyncEnumerator", type, type),
            Method("MoveNextAsync", type, host.BooleanType), Method("Current", type, type));
        var node = new BoundForStatement(null, iteration, new BoundUnitExpression(type), new BoundBreakStatement());
        var result = Assert.IsType<BoundBlockStatement>(new AwaitLoopLowering(host).VisitStatement(node));
        var iterator = Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(result.Statements.First()).Declarators);
        Assert.Empty(Assert.IsType<BoundInvocationExpression>(iterator.Initializer).Arguments);
        Assert.Same(host.BooleanType, Assert.Single(host.Targets));
        Assert.Single(host.Awaits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OtherOrIncompleteLoopsRetainLabels(bool asyncLoop)
    {
        var host = new Host();
        var type = host.UnitType;
        var iteration = new ForIterationInfo(asyncLoop ? ForIterationKind.Async : ForIterationKind.NonGeneric, type);
        var loop = new BoundForStatement(null, iteration, new BoundUnitExpression(type), new BoundBreakStatement());
        var labeled = new BoundLabeledStatement(Make<LabelSymbol>(SymbolKind.Label, "loop"), loop);
        Assert.Same(labeled, new AwaitLoopLowering(host).VisitStatement(labeled));
        Assert.Empty(host.Awaits);
    }

    private static MethodSymbol Method(string name, NamedTypeSymbol owner, TypeSymbol result)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_ContainingType", owner);
        Set(method, "get_ReturnType", result);
        Set(method, "get_IsStatic", false);
        Set(method, "get_IsExtensionMethod", false);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        return method;
    }
}
