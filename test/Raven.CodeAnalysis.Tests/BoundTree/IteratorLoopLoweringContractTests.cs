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
        UseDisposalContractTests.Services disposal, SynthesizedIteratorTypeSymbol machine)
        : IteratorMoveNextRewriter(operators, disposal, new Conversions(), machine, machine.MoveNextMethod)
    {
        protected override BoundExpression LowerMatchExpression(BoundMatchExpression expression) => expression;
        protected override BoundStatement LowerMatchStatement(BoundMatchStatement statement) => statement;
    }

    private static StateMachineServices IteratorServices()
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
