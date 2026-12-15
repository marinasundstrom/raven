using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class RuntimeAsyncContractTests
{
    [Theory]
    [InlineData(SpecialType.System_Threading_Tasks_Task, "System.Threading.Tasks.Task")]
    [InlineData(SpecialType.System_Threading_Tasks_Task_T, "System.Threading.Tasks.Task`1")]
    public void TaskUsesSpecialTypeIdentity(SpecialType kind, string expected)
    {
        var alias = Named("Core", "Alias");
        Set(alias, "get_IsNullable", false);
        Set(alias, "get_SpecialType", kind);
        Assert.Equal(expected, DotNetRuntimeAsync.DirectAwaitParameter(alias));
    }

    [Theory]
    [InlineData("System.Threading.Tasks.ValueTask", true)]
    [InlineData("System.Threading.Tasks.ValueTask`1", true)]
    [InlineData("System.Runtime.CompilerServices.ConfiguredTaskAwaitable", true)]
    [InlineData("System.Runtime.CompilerServices.ConfiguredTaskAwaitable`1", true)]
    [InlineData("System.Runtime.CompilerServices.ConfiguredValueTaskAwaitable", true)]
    [InlineData("System.Runtime.CompilerServices.ConfiguredValueTaskAwaitable`1", true)]
    [InlineData("System.Threading.Tasks.Task", false)]
    [InlineData("Example.ValueTask", false)]
    [InlineData("System.Threading.Tasks.ValueTask`2", false)]
    public void DirectAwaitUsesOriginalDefinition(string name, bool direct)
    {
        var definition = Named("Core", name);
        var constructed = Named("Core", "Constructed");
        Set(constructed, "get_IsNullable", false);
        Set(constructed, "get_OriginalDefinition", definition);
        Assert.Equal(direct ? name : null, DotNetRuntimeAsync.DirectAwaitParameter(constructed));
    }
}
