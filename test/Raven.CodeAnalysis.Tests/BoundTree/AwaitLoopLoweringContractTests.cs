using System.Collections.Immutable;

using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AwaitLoopLoweringContractTests
{
    private sealed class Host : AwaitLoopLowering
    {
        public override TypeSymbol UnitType { get; } = Value("Unit");
        public override TypeSymbol BooleanType { get; } = Value("Bool");
        public List<BoundExpression> Awaits { get; } = [];
        public List<TypeSymbol> Targets { get; } = [];

        private static NamedTypeSymbol Value(string name)
        {
            var type = Named("Core", name);
            Set(type, "get_IsValueType", true);
            return type;
        }

        public override LocalSymbol Enumerator(TypeSymbol type)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, "iterator");
            Set(local, "get_Type", type);
            return local;
        }

        public override bool IsCancellationToken(ParameterSymbol parameter) => parameter.Name == "token";

        public override BoundExpression Await(BoundExpression operand)
        {
            Awaits.Add(operand);
            return operand;
        }

        public override BoundExpression Convert(BoundExpression value, TypeSymbol type)
        {
            Targets.Add(type);
            return value;
        }
    }

    private sealed class Services(NamedTypeSymbol? token) : AwaitForServices
    {
        private readonly PortableLoopLoweringContractTests.Services _types = new();
        internal int TokenLookups { get; private set; }
        internal int Conversions { get; private set; }

        public NamedTypeSymbol? CancellationTokenType
        {
            get
            {
                TokenLookups++;
                return token;
            }
        }

        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => _types.GetSpecialType(specialType);

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Assert.True(includeUserDefined);
            Conversions++;
            return new Conversion(isImplicit: true, isReference: true);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AdapterPreservesAwaiterAndMapsVoidToUnit(bool returnsVoid)
    {
        var services = new Services(null);
        var visitor = new AwaitForLowerer(Make<Symbol>(SymbolKind.Method, "Run"), services);
        var fixture = new AwaitablePatternContractTests.Fixture();
        var result = services.GetSpecialType(returnsVoid ? SpecialType.System_Void : SpecialType.System_Boolean);
        Set(fixture.GetResult, "get_ReturnType", result);
        var input = new BoundUnitExpression(fixture.Input);

        var awaited = Assert.IsType<BoundAwaitExpression>(visitor.Await(input));
        Assert.Same(input, awaited.Expression);
        Assert.Same(fixture.GetAwaiter, awaited.GetAwaiterMethod);
        Assert.Same(fixture.GetResult, awaited.GetResultMethod);
        Assert.Same(fixture.IsCompleted, awaited.IsCompletedProperty);
        Assert.Same(fixture.Awaiter, awaited.AwaiterType);
        Assert.Same(returnsVoid ? visitor.UnitType : visitor.BooleanType, awaited.ResultType);
        Assert.Same(awaited, visitor.Convert(awaited, awaited.ResultType));
        Assert.Equal(0, services.Conversions);
        var target = services.GetSpecialType(SpecialType.System_Object);
        var converted = Assert.IsType<BoundConversionExpression>(visitor.Convert(awaited, target));
        Assert.Same(target, converted.Type);
        Assert.Equal(1, services.Conversions);
        Assert.Equal(0, services.TokenLookups);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AdapterCachesTokenResolutionWithinOneRewrite(bool available)
    {
        var token = Named("Core", "CancellationToken");
        var services = new Services(available ? token : null);
        var owner = Make<Symbol>(SymbolKind.Method, "Run");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "ct");
        Set(parameter, "get_Type", token);
        var visitor = new AwaitForLowerer(owner, services);
        Assert.Equal(available, visitor.IsCancellationToken(parameter));
        Assert.Equal(available, visitor.IsCancellationToken(parameter));
        Assert.Equal(1, services.TokenLookups);
        Assert.Equal(available, new AwaitForLowerer(owner, services).IsCancellationToken(parameter));
        Assert.Equal(2, services.TokenLookups);
    }

    [Fact]
    public void RewriteAwaitsMoveNextAndDisposesInFinallyWithoutCatch()
    {
        var services = new Services(null);
        var owner = Make<Symbol>(SymbolKind.Method, "Run");
        Set(owner, "get_ContainingNamespace", null);
        var cursor = Named("Core", "Cursor");
        Set(cursor, "get_IsValueType", true);
        var next = new AwaitablePatternContractTests.Fixture();
        var cleanup = new AwaitablePatternContractTests.Fixture();
        Set(next.Input, "get_IsValueType", true);
        Set(cleanup.Input, "get_IsValueType", true);
        Set(next.GetResult, "get_ReturnType", services.GetSpecialType(SpecialType.System_Boolean));
        Set(cleanup.GetResult, "get_ReturnType", services.GetSpecialType(SpecialType.System_Void));
        var iteration = ForIterationInfo.ForAsync(cursor, Method("GetAsyncEnumerator", cursor, cursor),
            Method("MoveNextAsync", cursor, next.Input), Method("Current", cursor, cursor),
            Method("DisposeAsync", cursor, cleanup.Input));
        var loop = new BoundForStatement(null, iteration, new BoundUnitExpression(cursor), new BoundBreakStatement());

        var local = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var unchanged = new BoundBlockStatement([new BoundExpressionStatement(new BoundUnitExpression(cursor))]);
        var input = new BoundBlockStatement([unchanged, loop], [local], introduceILScope: false);
        var body = AwaitForLowerer.Rewrite(services, owner, input);
        Assert.Same(unchanged, body.Statements.First());
        Assert.Same(loop, input.Statements.Last());
        Assert.Same(local, Assert.Single(body.LocalsToDispose));
        Assert.False(body.IntroduceILScope);
        var expanded = Assert.IsType<BoundBlockStatement>(body.Statements.Last());
        var lifetime = Assert.IsType<BoundTryStatement>(expanded.Statements.Last());
        Assert.Empty(lifetime.CatchClauses);
        var repeated = Assert.IsType<BoundWhileStatement>(Assert.Single(lifetime.TryBlock.Statements));
        Assert.Same(next.GetResult, Assert.IsType<BoundAwaitExpression>(repeated.Condition).GetResultMethod);
        var dispose = Assert.IsType<BoundExpressionStatement>(Assert.Single(lifetime.FinallyBlock!.Statements));
        var awaited = Assert.IsType<BoundAwaitExpression>(dispose.Expression);
        Assert.Same(cleanup.GetResult, awaited.GetResultMethod);
        Assert.Same(services.GetSpecialType(SpecialType.System_Unit), awaited.ResultType);
    }

    [Fact]
    public void AdapterCreatesDistinctLocalsOwnedByTheEnclosingMethod()
    {
        var services = new Services(null);
        var owner = Make<Symbol>(SymbolKind.Method, "Run");
        Set(owner, "get_ContainingNamespace", null);
        var cursor = Named("Core", "Cursor");
        var visitor = new AwaitForLowerer(owner, services);
        var first = visitor.Enumerator(cursor);
        var second = visitor.Enumerator(cursor);
        Assert.NotEqual(first.Name, second.Name);
        Assert.Same(owner, first.ContainingSymbol);
        Assert.Same(cursor, first.Type);
        Assert.True(first.IsMutable);
        var error = new BoundUnitExpression(Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error));
        Assert.Same(error, visitor.Await(error));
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
        var result = Assert.IsType<BoundBlockStatement>(host.VisitStatement(node));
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
        var result = Assert.IsType<BoundBlockStatement>(host.VisitStatement(loop));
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
        var result = Assert.IsType<BoundBlockStatement>(host.VisitStatement(node));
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
        Assert.Same(labeled, host.VisitStatement(labeled));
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
