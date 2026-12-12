using Raven.CodeAnalysis.Scripting;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class SubmissionRuntimeContractTests
{
    [Fact]
    public void EmittedCallsCanResolvePublicGenericEntryPoints()
    {
        const System.Reflection.BindingFlags flags = System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static;
        var runtime = typeof(SubmissionRuntime);
        var get = runtime.GetMethod("Get", flags)!.MakeGenericMethod(typeof(int));
        var set = runtime.GetMethod("Set", flags)!.MakeGenericMethod(typeof(int));
        var setResult = runtime.GetMethod("SetResult", flags)!.MakeGenericMethod(typeof(int));
        Assert.Equal(typeof(int), get.ReturnType);
        Assert.Equal(typeof(void), set.ReturnType);
        Assert.Equal(typeof(void), setResult.ReturnType);
        using var scope = SubmissionRuntime.Enter([0]);
        set.Invoke(null, [0, 42]);
        setResult.Invoke(null, [get.Invoke(null, [0])]);
        Assert.True(SubmissionRuntime.TryGetResult(out var result));
        Assert.Equal(42, result);
    }

    [Fact]
    public void MissingScopeAndNullStorageAreRejected()
    {
        Assert.Throws<ArgumentNullException>("variables", () => SubmissionRuntime.Enter(null!));
        Assert.Throws<InvalidOperationException>(() => SubmissionRuntime.Get<int>(0));
        Assert.Throws<InvalidOperationException>(() => SubmissionRuntime.Set(0, 1));
        Assert.Throws<InvalidOperationException>(() => SubmissionRuntime.SetResult(1));
        Assert.Throws<InvalidOperationException>(() => SubmissionRuntime.TryGetResult(out _));
    }

    [Fact]
    public void TypedWritesUpdateCallerStorageAndPreserveNulls()
    {
        object?[] slots = [0, "text"];
        using var scope = SubmissionRuntime.Enter(slots);
        SubmissionRuntime.Set(0, 42);
        SubmissionRuntime.Set<string?>(1, null);
        Assert.Equal(42, slots[0]);
        Assert.Null(slots[1]);
        Assert.Equal(42, SubmissionRuntime.Get<int>(0));
        Assert.Null(SubmissionRuntime.Get<string?>(1));
        Assert.Throws<InvalidCastException>(() => SubmissionRuntime.Get<string>(0));
        Assert.Throws<IndexOutOfRangeException>(() => SubmissionRuntime.Get<int>(2));
    }

    [Fact]
    public void NestedScopesRestoreVariablesAndDistinguishNullFromNoResult()
    {
        using var outer = SubmissionRuntime.Enter([42]);
        SubmissionRuntime.SetResult("outer");
        var inner = SubmissionRuntime.Enter([7]);
        using (inner)
        {
            Assert.Equal(7, SubmissionRuntime.Get<int>(0));
            Assert.False(SubmissionRuntime.TryGetResult(out var absent));
            Assert.Null(absent);
            SubmissionRuntime.SetResult<object?>(null);
            Assert.True(SubmissionRuntime.TryGetResult(out var present));
            Assert.Null(present);
        }

        inner.Dispose();
        Assert.Equal(42, SubmissionRuntime.Get<int>(0));
        Assert.True(SubmissionRuntime.TryGetResult(out var result));
        Assert.Equal("outer", result);
    }

    [Fact]
    public async Task ChildExecutionContextCanReplaceItsScopeWithoutChangingParent()
    {
        using var outer = SubmissionRuntime.Enter([11]);
        await Task.Run(async () =>
        {
            Assert.Equal(11, SubmissionRuntime.Get<int>(0));
            using var inner = SubmissionRuntime.Enter([22]);
            await Task.Yield();
            Assert.Equal(22, SubmissionRuntime.Get<int>(0));
            SubmissionRuntime.SetResult(22);
        });
        Assert.Equal(11, SubmissionRuntime.Get<int>(0));
        Assert.False(SubmissionRuntime.TryGetResult(out _));
    }
}
