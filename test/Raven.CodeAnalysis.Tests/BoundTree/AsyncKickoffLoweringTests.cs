using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncKickoffLoweringTests
{
    [Theory]
    [InlineData(true, false)]
    [InlineData(true, true)]
    [InlineData(false, false)]
    [InlineData(false, true)]
    public void KickoffResolvesBuilderProtocolForTheSelectedMachine(bool heap, bool hasProtocol)
    {
        var services = StateMachinePortContractTests.Services(heap);
        var owner = services.GetSpecialType(SpecialType.System_Object);
        var unit = services.GetSpecialType(SpecialType.System_Void);
        var task = services.GetSpecialType(SpecialType.System_Threading_Tasks_Task);
        var builder = services.GetSpecialType(SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder);
        Set(builder, "get_IsValueType", true);
        Set(builder, "get_IsReferenceType", false);
        var method = new SourceMethodSymbol("Run", task, [], owner, owner, null, [], [], isStatic: false, isAsync: true);
        method.SetParameters([new SourceParameterSymbol("input", task, method, owner, null, [], [])]);
        var start = new SourceMethodSymbol("Start", unit, [], builder, builder, null, [], [], isStatic: false);
        var register = new SourceMethodSymbol("SetStateMachine", unit, [], builder, builder, null, [], [], isStatic: false);
        var create = new SourceMethodSymbol("Create", builder, [], builder, builder, null, [], [], isStatic: true);
        var contract = services.GetSpecialType(SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine);
        Set(contract, "get_IsRefLikeType", false);
        Set(unit, "get_IsValueType", true);
        Set(services.GetSpecialType(SpecialType.System_Unit), "get_IsValueType", true);
        start.SetParameters([new SourceParameterSymbol("machine", contract, start, builder, null, [], [], refKind: heap ? RefKind.None : RefKind.Ref)]);
        register.SetParameters([new SourceParameterSymbol("machine", contract, register, builder, null, [], [])]);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Task");
        Set(property, "get_Type", task);
        Set(property, "get_ContainingType", builder);
        if (hasProtocol)
        {
            Set(builder, "GetMembers", object? (object?[]? args) => args?.FirstOrDefault() switch
            {
                "Create" => ImmutableArray.Create<Symbol>(create),
                "Start" => ImmutableArray.Create<Symbol>(start),
                "SetStateMachine" => ImmutableArray.Create<Symbol>(register),
                null => ImmutableArray.Create<Symbol>(create, start, register, property),
                "Task" => ImmutableArray.Create<Symbol>(property),
                _ => ImmutableArray<Symbol>.Empty
            });
        }

        var machine = new SynthesizedAsyncStateMachineTypeSymbol(services, method, "State");
        var body = AsyncKickoffLowering.Rewrite(machine, method);
        var registration = AsyncKickoffLowering.SetStateMachineBody(machine);
        Assert.Equal(hasProtocol, registration is not null);
        var call = Assert.Single(body.Statements.OfType<BoundExpressionStatement>());
        var invocation = Assert.IsType<BoundInvocationExpression>(call.Expression);
        Assert.Same(hasProtocol ? start : machine.MoveNextMethod, invocation.Method);
        var result = Assert.Single(body.Statements.OfType<BoundReturnStatement>()).Expression;
        if (hasProtocol)
        {
            Assert.Same(property, result!.Symbol);
            Assert.Equal(!heap, Assert.Single(invocation.Arguments) is BoundAddressOfExpression);
            Assert.Same(register, Assert.Single(registration!.Statements.OfType<BoundExpressionStatement>()).Symbol);
        }
        else
        {
            Assert.Null(Assert.IsType<BoundLiteralExpression>(result).Value);
        }
    }
}
