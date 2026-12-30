using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncMoveNextBodyTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void AwaitedReturnRespectsResourceScopeAndExceptionPolicy(bool hasResource, bool capture)
    {
        var (machine, builder, awaitValue) = AsyncSuspensionLoweringTests.Create(false, true, false);
        var number = machine.Services.GetSpecialType(SpecialType.System_Int32);
        var unit = machine.Services.GetSpecialType(SpecialType.System_Unit);
        Set(number, "get_EnumUnderlyingType", null);
        Set(machine.Services, "get_CaptureAsyncExceptions", capture);
        var lookup = (Func<object?[]?, object?>)((IdentityProxy)machine.Services).Values["GetSpecialType"]!;
        var requestedException = false;
        Set(machine.Services, "GetSpecialType", (Func<object?[]?, object?>)(args =>
        {
            requestedException |= args![0] is SpecialType.System_Exception;
            return lookup(args);
        }));

        var method = new SourceMethodSymbol("SetResult", unit, [], machine, machine, null, [], []);
        method.SetParameters([new SourceParameterSymbol("value", number, method, machine, null, [], [])]);
        var members = new SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers(
            builder.BuilderField, null, null, null, method, null, builder.AwaitOnCompleted, null);
        var disposal = new UseDisposalContractTests.Services();
        var exit = new BoundReturnStatement(awaitValue(number));
        var body = new BoundBlockStatement([exit]);
        if (hasResource)
        {
            var (type, _) = UseDisposalContractTests.Protocol("IDisposable");
            Set(type, "get_IsReferenceType", true);
            Set(type, "get_IsValueType", false);
            disposal.Types[("System.IDisposable", null)] = type;
            var local = new SourceLocalSymbol("resource", type, false, machine.MoveNextMethod, machine, null, [], []);
            var declaration = new BoundLocalDeclarationStatement(
                [new BoundVariableDeclarator(local, new BoundDefaultValueExpression(type))], isUsing: true);
            body = new BoundBlockStatement([declaration, exit], [local]);
        }

        machine.SetOriginalBody(body);
        var lowering = new AsyncMoveNextBody(machine, members, new PortableLoopLoweringContractTests.Services(), disposal, false);
        var calls = 0;
        var result = lowering.Build((owner, block) =>
        {
            Assert.Same(machine.MoveNextMethod, owner);
            Assert.False(BoundAwaitAnalysis.ContainsAwait(block));
            calls++;
            return block;
        });

        Assert.Equal(hasResource ? 2 : 1, calls);
        Assert.Equal(capture, requestedException);
        Assert.Equal(hasResource ? 1 : 0, machine.HoistedLocalsToDispose.Length);
        Assert.Same(body, machine.OriginalBody);
        Assert.True(BoundAwaitAnalysis.ContainsAwait(body));
        Assert.False(BoundAwaitAnalysis.ContainsAwait(result));
    }
}
