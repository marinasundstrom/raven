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
        var services = StateMachinePortContractTests.Services(heap);
        var owner = services.GetSpecialType(SpecialType.System_Object);
        var number = services.GetSpecialType(SpecialType.System_Int32);
        var unit = services.GetSpecialType(SpecialType.System_Unit);
        var boolean = services.GetSpecialType(SpecialType.System_Boolean);
        var method = new SourceMethodSymbol("Run", number, [], owner, owner, null, [], [], isAsync: true);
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
        var lowering = new AsyncSuspensionLowering(machine, builder, cancellation);
        var outer = new BoundBlockStatement([]);
        var inner = new BoundBlockStatement([]);
        var first = lowering.Lower(Await(number), [outer, inner]);
        var exit = lowering.CancellationLabel;
        var second = lowering.Lower(Await(unit), [outer]);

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
