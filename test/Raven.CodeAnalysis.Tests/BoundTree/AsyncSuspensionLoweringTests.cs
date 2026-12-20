using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncSuspensionLoweringTests
{
    [Theory]
    [InlineData(false, false, false)]
    [InlineData(false, true, true)]
    [InlineData(true, false, true)]
    [InlineData(true, true, false)]
    public void SuspensionsRetainResultTypesGuardPathsAndDistinctStorage(bool heap, bool byRef, bool cancellation)
    {
        var (machine, builder, awaitValue) = Create(heap, byRef, cancellation);
        var number = machine.Services.GetSpecialType(SpecialType.System_Int32);
        var unit = machine.Services.GetSpecialType(SpecialType.System_Unit);
        var awaiter = machine.Services.GetSpecialType(SpecialType.System_Int64);
        var lowering = new AsyncSuspensionLowering(machine, builder, cancellation);
        var outer = new BoundBlockStatement([]);
        var inner = new BoundBlockStatement([]);
        var first = lowering.Lower(awaitValue(number), [outer, inner]);
        var exit = lowering.CancellationLabel;
        var second = lowering.Lower(awaitValue(unit), [outer]);

        Assert.Same(number, first.Type);
        Assert.Same(unit, second.Type);
        Assert.Equal(cancellation, exit is not null);
        Assert.Same(exit, lowering.CancellationLabel);
        Assert.Equal(2, lowering.Points.Count);
        Assert.Equal(0, lowering.Points[0].State);
        Assert.Equal(1, lowering.Points[1].State);
        Assert.NotSame(lowering.Points[0].Label, lowering.Points[1].Label);
        Assert.Equal<BoundBlockStatement>([outer, inner], lowering.Points[0].GuardPath);
        Assert.Same(outer, Assert.Single(lowering.Points[1].GuardPath));
        Assert.Equal(2, machine.HoistedLocals.Length);
        Assert.NotSame(machine.HoistedLocals[0], machine.HoistedLocals[1]);
        Assert.All(machine.HoistedLocals, field => Assert.Same(awaiter, field.Type));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void TryAwaitPreservesScopeAndMapsNestedGuards(bool hasPayload)
    {
        var (machine, builder, awaitValue) = Create(false, true, false);
        var services = machine.Services;
        var owner = services.GetSpecialType(SpecialType.System_Object);
        var unit = services.GetSpecialType(SpecialType.System_Unit);
        var number = services.GetSpecialType(SpecialType.System_Int32);
        var exception = services.GetSpecialType(SpecialType.System_Exception);
        var visitor = new AsyncAwaitRewriter(machine, builder, false, new PortableLoopLoweringContractTests.Services());
        var resource = new SourceLocalSymbol("resource", owner, false, machine.MoveNextMethod, machine, null, [], []);
        var operand = new BoundBlockExpression([
            new BoundExpressionStatement(awaitValue(unit)),
            new BoundExpressionStatement(new BoundDefaultValueExpression(hasPayload ? number : unit))
        ], unit, [resource], introduceILScope: false);
        var projection = new BoundTryExpression(operand, exception, owner, Constructor(hasPayload ? number : null), Constructor(exception));
        var outer = new BoundTryStatement(new BoundBlockStatement([new BoundExpressionStatement(projection)]),
            [new BoundCatchClause(exception, null, null, null, new BoundBlockStatement([]))], null);

        var rewritten = Assert.IsType<BoundTryStatement>(visitor.VisitStatement(outer));
        var guards = Assert.Single(visitor.GetDispatches()).GuardPath;
        Assert.Equal(2, guards.Length);
        Assert.Same(rewritten.TryBlock, guards[0]);
        Assert.False(guards[1].IntroduceILScope);
        Assert.Same(resource, Assert.Single(guards[1].LocalsToDispose));
        var statement = Assert.IsType<BoundExpressionStatement>(Assert.Single(rewritten.TryBlock.Statements));
        var result = Assert.IsType<BoundBlockExpression>(statement.Expression);
        Assert.Same(owner, result.Type);
        Assert.Same(unit, result.UnitType);
        Assert.False(BoundAwaitAnalysis.ContainsAwait(rewritten));

        SourceMethodSymbol Constructor(TypeSymbol? payload)
        {
            var constructor = new SourceMethodSymbol(".ctor", unit, [], owner, owner, null, [], []);
            if (payload is not null)
                constructor.SetParameters([new SourceParameterSymbol("value", payload, constructor, owner, null, [], [])]);
            return constructor;
        }
    }

    [Fact]
    public void CatchGuardUsesTheParameterFieldOfTheCurrentMachine()
    {
        var (machine, builder, _) = Create(false, false, false);
        var visitor = new AsyncAwaitRewriter(machine, builder, false, new PortableLoopLoweringContractTests.Services());
        var parameter = Assert.Single(machine.ParameterFieldMap);
        var exception = machine.Services.GetSpecialType(SpecialType.System_Exception);
        var guard = new BoundParameterAccess(parameter.Key);
        var clause = new BoundCatchClause(exception, null, null, guard, new BoundBlockStatement([]));
        var original = new BoundTryStatement(new BoundBlockStatement([]), [clause], null);
        var rewritten = Assert.IsType<BoundTryStatement>(visitor.VisitStatement(original));

        Assert.Same(parameter.Value, Assert.Single(rewritten.CatchClauses).Guard!.Symbol);
        Assert.Same(parameter.Key, guard.Symbol);
        Assert.Empty(visitor.GetDispatches());
    }

    [Fact]
    public void UnsuspendedTryKeepsItsIdentityAndDoesNotGuardLaterAwaits()
    {
        var (machine, builder, awaitValue) = Create(false, false, false);
        var number = machine.Services.GetSpecialType(SpecialType.System_Int32);
        var exception = machine.Services.GetSpecialType(SpecialType.System_Exception);
        var visitor = new AsyncAwaitRewriter(machine, builder, false, new PortableLoopLoweringContractTests.Services());
        var original = new BoundTryExpression(new BoundDefaultValueExpression(number), exception, machine,
            machine.Constructor, machine.Constructor);

        Assert.Same(original, visitor.VisitExpression(original));
        visitor.VisitExpression(awaitValue(number));
        Assert.Empty(Assert.Single(visitor.GetDispatches()).GuardPath);
    }

    internal static (SynthesizedAsyncStateMachineTypeSymbol Machine,
        SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers Builder, Func<TypeSymbol, BoundAwaitExpression> Await)
        Create(bool heap, bool byRef, bool cancellation)
    {
        var services = StateMachinePortContractTests.Services(heap);
        var owner = services.GetSpecialType(SpecialType.System_Object);
        var number = services.GetSpecialType(SpecialType.System_Int32);
        var unit = services.GetSpecialType(SpecialType.System_Unit);
        var boolean = services.GetSpecialType(SpecialType.System_Boolean);
        var method = new SourceMethodSymbol("Run", number, [], owner, owner, null, [], [], isAsync: true);
        method.SetParameters([new SourceParameterSymbol("handle", boolean, method, owner, null, [], [])]);
        var machine = new SynthesizedAsyncStateMachineTypeSymbol(services, method, "State");
        var awaiter = services.GetSpecialType(SpecialType.System_Int64);
        foreach (var type in new[] { number, unit, awaiter, machine.BuilderField.Type })
        {
            Set(type, "get_IsValueType", true);
            Set(type, "get_IsReferenceType", false);
        }
        Set(awaiter, "get_IsRefLikeType", false);
        var completed = Property("IsCompleted", boolean);
        if (cancellation)
            Set(awaiter, "GetMembers", ImmutableArray.Create<Symbol>(Property("IsCancelled", boolean)));
        else
            ((IdentityProxy)awaiter).Values.Remove("GetMembers");

        var schedule = Method("AwaitOnCompleted", unit);
        var kind = byRef ? RefKind.Ref : RefKind.None;
        schedule.SetParameters([
            new SourceParameterSymbol("awaiter", awaiter, schedule, owner, null, [], [], refKind: kind),
            new SourceParameterSymbol("machine", machine, schedule, owner, null, [], [], refKind: kind)
        ]);
        var builder = new SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers(
            machine.BuilderField, null, null, null, null, null, schedule, null);
        return (machine, builder, Await);

        SourceMethodSymbol Method(string name, TypeSymbol type) => new(name, type, [], owner, owner, null, [], []);

        BoundAwaitExpression Await(TypeSymbol type) => new(new BoundDefaultValueExpression(owner), type, awaiter,
            Method("GetAwaiter", awaiter), Method("GetResult", type), completed);
    }

    private static PropertySymbol Property(string name, TypeSymbol type)
    {
        var property = Make<PropertySymbol>(SymbolKind.Property, name);
        var getter = Make<MethodSymbol>(SymbolKind.Method, "get_" + name);
        Set(getter, "get_IsStatic", false);
        Set(getter, "get_DeclaredAccessibility", Accessibility.Public);
        Set(property, "get_GetMethod", getter);
        Set(property, "get_IsStatic", false);
        Set(property, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(property, "get_Type", type);
        return property;
    }
}
