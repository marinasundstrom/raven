using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IteratorLoopLoweringContractTests
{
    private sealed class Conversions : TypeInferenceServices
    {
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) =>
            new(isIdentity: ReferenceEquals(source, destination));
    }

    private sealed class Visitor(PortableLoopLoweringContractTests.Services operators,
        UseDisposalContractTests.Services disposal, SynthesizedIteratorTypeSymbol machine)
        : IteratorLoopLowering(operators, disposal, new Conversions(), machine, machine.MoveNextMethod)
    {
        internal bool InsideCleanup => CurrentFinally is not null;
        internal BoundBlockStatement? SuspendedCleanup { get; private set; }

        public override BoundNode? VisitYieldStatement(BoundYieldStatement node)
        {
            SuspendedCleanup = CurrentFinally?.FinallyBlock;
            Dispatch.Allocate();
            return node;
        }
    }

    private sealed class MoveNext(PortableLoopLoweringContractTests.Services operators,
        UseDisposalContractTests.Services disposal, SynthesizedIteratorTypeSymbol machine, SourceMethodSymbol? owner = null)
        : IteratorMoveNextRewriter(operators, disposal, new Conversions(), machine, owner ?? machine.MoveNextMethod)
    {
        protected override BoundExpression LowerMatchExpression(BoundMatchExpression expression) => expression;
        protected override BoundStatement LowerMatchStatement(BoundMatchStatement statement) => statement;
    }

    internal class BodyServices : IteratorBodyServices
    {
        private readonly PortableLoopLoweringContractTests.Services _operators = new();
        private readonly UseDisposalContractTests.Services _disposal = new();

        public BinaryOperatorServices Operators => _operators;
        public UseLoweringServices Disposal => _disposal;
        public NamedTypeSymbol? ResetExceptionType => null;
        internal int Preparations { get; private set; }
        internal List<SourceMethodSymbol> AsyncMethods { get; } = [];

        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => _operators.GetSpecialType(specialType);

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) =>
            new(isIdentity: ReferenceEquals(source, destination));

        public NamedTypeSymbol? CancellationTokenType => null;

        public IteratorMoveNextRewriter CreateMoveNextRewriter(SynthesizedIteratorTypeSymbol machine, SourceMethodSymbol owner)
        {
            Preparations++;
            Assert.Same(machine.AsyncMoveNextMethod ?? machine.MoveNextMethod, owner);
            return new MoveNext(_operators, _disposal, machine, owner);
        }

        public BoundBlockStatement RewriteAsync(SourceMethodSymbol method, BoundBlockStatement body)
        {
            AsyncMethods.Add(method);
            return body;
        }
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void IteratorBodiesAreAssignedOnceAndOnlyAsyncMethodsUseAsyncLowering(bool asyncIterator, bool awaits)
    {
        var services = new BodyServices();
        var symbols = IteratorServices();
        var boolean = symbols.GetSpecialType(SpecialType.System_Boolean);
        Set(boolean, "get_IsValueType", true);
        Set(boolean, "get_IsReferenceType", false);
        Set(symbols.ErrorTypeSymbol, "get_IsReferenceType", false);
        var enumerable = symbols.GetSpecialType(SpecialType.System_Collections_Generic_IEnumerable_T);
        Set(enumerable, "Construct", enumerable);
        var item = services.GetSpecialType(SpecialType.System_Boolean);
        var method = new SourceMethodSymbol("Values", item, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isStatic: true, isAsync: asyncIterator);
        var kind = asyncIterator ? IteratorMethodKind.AsyncEnumerable : IteratorMethodKind.Enumerable;
        var machine = new SynthesizedIteratorTypeSymbol(symbols, method, "Iterator", kind, item);
        BoundExpression value = new BoundDefaultValueExpression(item);
        if (awaits)
        {
            value = new BoundAwaitExpression(value, item, item,
                Make<MethodSymbol>(SymbolKind.Method, "GetAwaiter"),
                Make<MethodSymbol>(SymbolKind.Method, "GetResult"),
                Make<PropertySymbol>(SymbolKind.Property, "IsCompleted"));
        }

        var body = new BoundBlockStatement([new BoundYieldStatement(value, item, kind)]);

        IteratorBodyLowering.Ensure(services, machine, body);
        var move = machine.MoveNextBody;
        Assert.NotNull(move);
        Assert.False(IteratorAnalysis.ContainsYield(move));
        Assert.NotNull(machine.CurrentGetterBody);
        Assert.NotNull(machine.NonGenericCurrentGetterBody);
        Assert.Equal(asyncIterator, machine.AsyncMoveNextBody is not null);
        Assert.Equal(asyncIterator, machine.AsyncDisposeBody is not null);
        Assert.Equal(asyncIterator, machine.AsyncGetEnumeratorBody is not null);
        Assert.Equal(!asyncIterator, machine.DisposeBody is not null);
        Assert.Equal(!asyncIterator, machine.ResetBody is not null);
        Assert.Equal(!asyncIterator, machine.GenericGetEnumeratorBody is not null);
        Assert.Equal(!asyncIterator, machine.NonGenericGetEnumeratorBody is not null);
        if (awaits)
        {
            var result = Assert.IsType<BoundReturnStatement>(Assert.Single(move.Statements));
            Assert.False(Assert.IsType<bool>(Assert.IsType<BoundLiteralExpression>(result.Expression).Value));
        }

        IteratorBodyLowering.Ensure(services, machine, new BoundBlockStatement([]));
        Assert.Same(body, machine.OriginalBody);
        Assert.Same(move, machine.MoveNextBody);
        Assert.Equal(1, services.Preparations);
        Assert.Equal(asyncIterator ? (awaits ? 2 : 1) : 0, services.AsyncMethods.Count);
        if (asyncIterator)
            Assert.Same(machine.AsyncDisposeMethod, services.AsyncMethods.Last());
        if (awaits)
            Assert.Same(machine.AsyncMoveNextMethod, services.AsyncMethods.First());
    }

    internal static StateMachineServices IteratorServices()
    {
        var services = StateMachinePortContractTests.Services(false);
        var generic = services.GetSpecialType(SpecialType.System_Collections_Generic_IEnumerator_T);
        Set(generic, "Construct", generic);
        var integer = services.GetSpecialType(SpecialType.System_Int32);
        Set(integer, "get_EnumUnderlyingType", null);
        Set(integer, "get_IsValueType", true);
        Set(integer, "get_IsReferenceType", false);
        var enumerator = services.GetSpecialType(SpecialType.System_Collections_IEnumerator);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Current");
        Set(property, "get_GetMethod", Make<MethodSymbol>(SymbolKind.Method, "get_Current"));
        Set(enumerator, "GetMembers", System.Collections.Immutable.ImmutableArray.Create<Symbol>(property));
        return services;
    }

    private static (MoveNext Visitor, SynthesizedIteratorTypeSymbol Machine, SourceParameterSymbol Parameter) CreateVisitor()
    {
        var operators = new PortableLoopLoweringContractTests.Services();
        var item = operators.GetSpecialType(SpecialType.System_Boolean);
        var method = new SourceMethodSymbol("Values", item, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isStatic: true);
        var parameter = new SourceParameterSymbol("enabled", item, method, null, null, [], []);
        method.SetParameters([parameter]);
        var machine = new SynthesizedIteratorTypeSymbol(IteratorServices(), method, "Iterator", IteratorMethodKind.Enumerator, item);
        return (new MoveNext(operators, new UseDisposalContractTests.Services(), machine), machine, parameter);
    }

    [Fact]
    public void MatchPatternsReadIteratorFieldsBeforeLowering()
    {
        var (visitor, machine, parameter) = CreateVisitor();
        var input = new BoundParameterAccess(parameter);
        var pattern = new BoundConstantPattern(input);
        var original = new BoundMatchStatement(input, [new BoundMatchArm(pattern, null, input)]);
        var result = Assert.IsType<BoundMatchStatement>(visitor.VisitStatement(original));
        var arm = Assert.Single(result.Arms);
        Assert.Same(machine.ParameterFieldMap[parameter], Assert.IsType<BoundConstantPattern>(arm.Pattern).Expression!.Symbol);
        Assert.Same(machine.ParameterFieldMap[parameter], arm.Expression.Symbol);
    }

    [Fact]
    public void IteratorLambdaKeepsOuterLocalsInTheClosure()
    {
        var services = IteratorServices();
        var item = services.GetSpecialType(SpecialType.System_Int32);
        var outer = new SourceMethodSymbol("Outer", item, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isStatic: true);
        var lambda = new SourceLambdaSymbol([], item, outer);
        var local = new SourceLocalSymbol("value", item, true, outer, null, null, [], []);
        lambda.SetCapturedVariables([local]);
        var closure = Named("Core", "Closure");
        var machine = new SynthesizedIteratorTypeSymbol(services, lambda, "Iterator", IteratorMethodKind.Enumerator, item, closure);
        var visitor = new MoveNext(new PortableLoopLoweringContractTests.Services(), new UseDisposalContractTests.Services(), machine);
        var body = new BoundBlockStatement([new BoundYieldStatement(new BoundLocalAccess(local), item, IteratorMethodKind.Enumerator)]);

        visitor.Rewrite(body);

        Assert.Null(machine.ThisField);
        Assert.Equal(SpecialType.System_Object, machine.ClosureField!.Type.SpecialType);
        Assert.Empty(machine.HoistedLocals);
        Assert.False(machine.TryGetHoistedLocalField(local, out _));

        var factory = IteratorConstructionLowering.Rewrite(new BodyServices(), lambda, machine);
        var assignment = Assert.IsType<BoundAssignmentStatement>(factory.Statements.ElementAt(1));
        var store = Assert.IsType<BoundFieldAssignmentExpression>(assignment.Expression);
        Assert.Same(machine.ClosureField, store.Field);
        Assert.IsType<BoundSelfExpression>(store.Right);
    }

    [Fact]
    public void FilterAndAddressUseTheCapturedParameter()
    {
        var (visitor, machine, parameter) = CreateVisitor();
        var handler = new BoundCatchClause(parameter.Type, null, null, new BoundParameterAccess(parameter), new BoundBlockStatement([]));
        var region = new BoundTryStatement(new BoundBlockStatement([]), [handler], null);
        var rewritten = Assert.IsType<BoundTryStatement>(visitor.VisitTryStatement(region));
        var guard = Assert.IsType<BoundFieldAccess>(Assert.Single(rewritten.CatchClauses).Guard);
        Assert.Same(machine.ParameterFieldMap[parameter], guard.Field);

        var address = new BoundAddressOfExpression(parameter, parameter.Type, isUntypedOutDeclaration: true);
        var captured = Assert.IsType<BoundAddressOfExpression>(visitor.VisitAddressOfExpression(address));
        Assert.Same(guard.Field, captured.Symbol);
        Assert.True(captured.IsUntypedOutDeclaration);
        Assert.False(captured.IsOutDiscard);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlySuspensionWithPendingCleanupBuildsDispose(bool cleanup)
    {
        var (visitor, machine, parameter) = CreateVisitor();
        var yieldValue = new BoundYieldStatement(new BoundParameterAccess(parameter), parameter.Type, IteratorMethodKind.Enumerator);
        var body = new BoundBlockStatement([yieldValue]);
        if (cleanup)
            body = new BoundBlockStatement([new BoundTryStatement(body, [], new BoundBlockStatement([new BoundExpressionStatement(new BoundParameterAccess(parameter))]))]);

        var rewritten = visitor.Rewrite(body);
        Assert.False(IteratorAnalysis.ContainsYield(rewritten));
        Assert.Equal(cleanup, visitor.DisposeBody is not null);
        Assert.Empty(machine.HoistedLocals);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SuspensionInsideEnumerationTracksCleanupOnlyAfterAcquisition(bool extension)
    {
        var services = IteratorServices();
        var operators = new PortableLoopLoweringContractTests.Services();
        var disposal = new UseDisposalContractTests.Services();
        var item = operators.GetSpecialType(SpecialType.System_Int32);
        var method = new SourceMethodSymbol("Values", item, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isStatic: true);
        var machine = new SynthesizedIteratorTypeSymbol(services, method, "Iterator", IteratorMethodKind.Enumerator, item);
        var visitor = new Visitor(operators, disposal, machine);
        var (cursor, _) = UseDisposalContractTests.Protocol("IDisposable");
        Set(cursor, "get_IsReferenceType", true);
        Set(cursor, "get_IsValueType", false);
        disposal.Types[("System.IDisposable", null)] = cursor;
        var source = Named("Core", "Items");
        var get = PortableLoopLoweringContractTests.Method("GetEnumerator", source, cursor);
        Set(get, "get_IsExtensionMethod", extension);
        Set(get, "get_IsStatic", extension);
        var move = PortableLoopLoweringContractTests.Method("MoveNext", cursor, operators.GetSpecialType(SpecialType.System_Boolean));
        var current = PortableLoopLoweringContractTests.Method("Current", cursor, item);
        var collection = new BoundUnitExpression(source);
        var loop = new BoundForStatement(null, ForIterationInfo.ForNonGeneric(item, get, move, current),
            collection, new BoundYieldStatement(new BoundDefaultValueExpression(item), item, IteratorMethodKind.Enumerator));
        var block = Assert.IsType<BoundBlockStatement>(visitor.VisitStatement(loop));
        Assert.False(visitor.InsideCleanup);
        Assert.NotNull(visitor.SuspendedCleanup);
        var assignment = Assert.IsType<BoundAssignmentStatement>(block.Statements.First());
        var store = Assert.IsType<BoundFieldAssignmentExpression>(assignment.Expression);
        Assert.Same(Assert.Single(machine.HoistedLocals), store.Field);
        var acquire = Assert.IsType<BoundInvocationExpression>(store.Right);
        Assert.Same(collection, extension ? acquire.ExtensionReceiver : acquire.Receiver);
        var protectedLoop = Assert.IsType<BoundBlockStatement>(block.Statements.Last());
        var region = Assert.Single(protectedLoop.Statements.OfType<BoundTryStatement>());
        Assert.Empty(region.CatchClauses);
        Assert.Same(visitor.SuspendedCleanup, region.FinallyBlock);
    }

    [Fact]
    public void CustomContractDoesNotProbeForDotNetDisposal()
    {
        var services = new UseDisposalContractTests.Services { DisposalContract = new("Native.Core", "Native.Disposable") };
        var cursor = Named("Core", "Cursor");
        Assert.Null(EnumeratorLowering.Cleanup(services, new BoundDefaultValueExpression(cursor)));
        Assert.DoesNotContain(services.Lookups, lookup => lookup.Name == "System.IDisposable");
    }
}
