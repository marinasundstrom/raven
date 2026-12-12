using DebugApi = Raven.CodeAnalysis.CodeGen.DebugUtils;

using System.Diagnostics;
using System.Reflection;
using System.Runtime.Loader;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[CollectionDefinition("Debug utility process state", DisableParallelization = true)]
public sealed class DebugUtilityProcessStateCollection { }

[Collection("Debug utility process state")]
[Trait("Target", "DotNet")]
public sealed class DebugUtilityContractTests
{
    [Theory]
    [InlineData(null, null, false)]
    [InlineData("1", null, true)]
    [InlineData("TrUe", null, true)]
    [InlineData(null, "TRUE", true)]
    [InlineData("0", "false", false)]
    [InlineData(" true", "1 ", false)]
    [InlineData("yes", "on", false)]
    [InlineData("0", "1", true)]
    public void FreshFlagsReadBothEnvironmentSwitches(string? primary, string? secondary, bool expected)
    {
        var oldPrimary = Environment.GetEnvironmentVariable("RAVEN_CODEGEN_DEBUG");
        var oldSecondary = Environment.GetEnvironmentVariable("RAVEN_DEBUG_CONSTRUCTED_METHOD");
        var context = new AssemblyLoadContext(null, isCollectible: true);
        try
        {
            Environment.SetEnvironmentVariable("RAVEN_CODEGEN_DEBUG", primary);
            Environment.SetEnvironmentVariable("RAVEN_DEBUG_CONSTRUCTED_METHOD", secondary);
            var flags = context.LoadFromAssemblyPath(typeof(DebugApi).Assembly.Location).GetType("Raven.CodeAnalysis.CodeGenFlags")!;
            var enabled = flags.GetProperty("PrintDebug")!;
            var nodes = flags.GetProperty("PrintEmittedBoundNodes")!;
            Assert.Equal(expected, enabled.GetValue(null));
            Assert.Equal(true, nodes.GetValue(null));
            enabled.SetValue(null, !expected);
            nodes.SetValue(null, false);
            Assert.Equal(!expected, enabled.GetValue(null));
            Assert.Equal(false, nodes.GetValue(null));
        }
        finally
        {
            Environment.SetEnvironmentVariable("RAVEN_CODEGEN_DEBUG", oldPrimary);
            Environment.SetEnvironmentVariable("RAVEN_DEBUG_CONSTRUCTED_METHOD", oldSecondary);
            context.Unload();
        }
    }

    [Fact]
    public void ConditionalMetadataIsRetainedOnBothOverloads()
    {
        var overloads = typeof(DebugApi).GetMethods().Where(method => method.Name == "PrintDebug").ToArray();
        Assert.Equal(2, overloads.Length);
        foreach (var method in overloads)
        {
            Assert.Equal(typeof(void), method.ReturnType);
            Assert.Equal("DEBUG", Assert.Single(method.GetCustomAttributes<ConditionalAttribute>()).ConditionString);
        }
    }

    [Fact]
    public void OutputAndPredicateRespectTheRuntimeFlag()
    {
        var api = typeof(DebugApi);
        var enabled = api.Assembly.GetType("Raven.CodeAnalysis.CodeGenFlags")!.GetProperty("PrintDebug")!;
        var previous = enabled.GetValue(null);
        var previousOutput = Console.Out;
        using var output = new StringWriter();
        try
        {
            Console.SetOut(output);
            var simple = api.GetMethod("PrintDebug", [typeof(string)])!;
            var conditional = api.GetMethod("PrintDebug", [typeof(string), typeof(Func<bool>)])!;
            var evaluations = 0;
            Func<bool> accept = () => { evaluations++; return true; };
            Func<bool> reject = () => { evaluations++; return false; };
            enabled.SetValue(null, false);
            simple.Invoke(null, ["disabled"]);
            conditional.Invoke(null, ["disabled", accept]);
            Assert.Equal(0, evaluations);
            enabled.SetValue(null, true);
            conditional.Invoke(null, ["rejected", reject]);
            conditional.Invoke(null, ["accepted", accept]);
            simple.Invoke(null, ["plain"]);
            Assert.Equal(2, evaluations);
            Assert.Equal("accepted" + Environment.NewLine + "plain" + Environment.NewLine, output.ToString());
        }
        finally
        {
            Console.SetOut(previousOutput);
            enabled.SetValue(null, previous);
        }
    }
}
