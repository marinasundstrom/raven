using System.Runtime.Loader;

using Raven.CodeAnalysis.Scripting;

namespace Raven.CodeAnalysis.Tests.CodeGen.Scripting;

[Trait("Target", "DotNet")]
public sealed class ScriptExecutionTests
{
    [Fact]
    public async Task ContinuationsKeepDistinctVariableAndResultTypes()
    {
        using var first = await RavenScript.RunAsync("""
            var count = 40
            var label = "before"
            count
            """);
        Assert.Equal(40, first.ReturnValue);

        using var next = await first.ContinueWithAsync("""
            count = count + 2
            label = "after"
            label
            """);
        Assert.Equal("after", next.ReturnValue);

        using var last = await next.ContinueWithAsync("count + label.Length");
        Assert.Equal(47, last.ReturnValue);
    }

    [Fact]
    public async Task FailedAndCanceledContinuationsLeaveLatestStateUsable()
    {
        using var first = await RavenScript.RunAsync("var value = 40");
        await Assert.ThrowsAsync<RavenCompilationException>(() => first.ContinueWithAsync("missingName"));
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() =>
            first.ContinueWithAsync("value = 0", new CancellationToken(canceled: true)));

        using var next = await first.ContinueWithAsync("value + 2");
        Assert.Equal(42, next.ReturnValue);
        Assert.Same(first.Script.Options, next.Script.Options);
        await Assert.ThrowsAsync<InvalidOperationException>(() => first.ContinueWithAsync("value"));
    }

    [Fact]
    public async Task DisposingEarlierStateClosesWholeChain()
    {
        using var first = await RavenScript.RunAsync("let value = 42");
        using var next = await first.ContinueWithAsync("value");
        first.Dispose();
        await Assert.ThrowsAsync<ObjectDisposedException>(() => next.ContinueWithAsync("value"));
    }

    [Fact]
    public async Task ScriptRuntimeFailureExposesOriginalException()
    {
        var failure = await Assert.ThrowsAsync<InvalidOperationException>(() =>
            RavenScript.RunAsync("throw System.InvalidOperationException(\"script failure\")"));
        Assert.Equal("script failure", failure.Message);
    }

    [Fact]
    public async Task RunAsync_ExecutesSubmission()
    {
        var originalOut = Console.Out;
        using var writer = new StringWriter();
        try
        {
            Console.SetOut(writer);
            using var state = await RavenScript.RunAsync("System.Console.WriteLine(42)");
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        Assert.Equal("42", writer.ToString().Trim());
    }

    [Fact]
    public async Task RunAsync_ReturnsTrailingExpressionValue()
    {
        using var state = await RavenScript.RunAsync("1 + 2");

        Assert.True(state.HasReturnValue);
        Assert.Equal(3, state.ReturnValue);
    }

    [Fact]
    public async Task RunAsync_UsesDefaultPreludeForLinqCollectionExpression()
    {
        using var state = await RavenScript.RunAsync(
            "[1, 2, 3].Where(x => x > 1).Count()");

        Assert.True(state.HasReturnValue);
        Assert.Equal(2, state.ReturnValue);
    }

    [Fact]
    public async Task ContinueWithAsync_ReturnsValueFromPreviousFunction()
    {
        using var first = await RavenScript.RunAsync(
            "func twice(value: int) -> int => value * 2");
        using var second = await first.ContinueWithAsync("twice(21)");

        Assert.True(second.HasReturnValue);
        Assert.Equal(42, second.ReturnValue);
    }

    [Fact]
    public async Task ContinueWithAsync_UsesFunctionDeclaredAfterEarlierSubmission()
    {
        using var first = await RavenScript.RunAsync("var value = 40");
        using var second = await first.ContinueWithAsync("value = value + 2");
        using var third = await second.ContinueWithAsync(
            "func addTwo(value: int) -> int {\nreturn value + 2\n}");
        using var fourth = await third.ContinueWithAsync("addTwo(value)");

        Assert.Equal(44, fourth.ReturnValue);
    }

    [Fact]
    public async Task ContinueWithAsync_FunctionCapturesPreviousVariable()
    {
        using var first = await RavenScript.RunAsync("var offset = 2");
        using var second = await first.ContinueWithAsync(
            "func addOffset(value: int) -> int => value + offset");
        using var third = await second.ContinueWithAsync("addOffset(40)");

        Assert.Equal(42, third.ReturnValue);
    }

    [Fact]
    public async Task ContinueWithAsync_UsesFunctionDeclaredWithExecutableCode()
    {
        using var first = await RavenScript.RunAsync(
            "var offset = 2\nfunc addOne(value: int) -> int => value + 1");
        using var second = await first.ContinueWithAsync("addOne(41) + offset - 2");

        Assert.Equal(42, second.ReturnValue);
    }

    [Fact]
    public async Task ContinueWithAsync_PreservesValueOfPreviousSubmissionType()
    {
        using var first = await RavenScript.RunAsync("class Widget {}");
        using var second = await first.ContinueWithAsync("let widget = Widget()");
        using var third = await second.ContinueWithAsync("widget.GetType().Name");

        var name = first.Compilation.AssemblyName;
        Assert.DoesNotContain(AssemblyLoadContext.Default.Assemblies, a => a.GetName().Name == name);
        var host = new Targets.DotNetHostRuntime();
        Assert.DoesNotContain(first.EmittedReference, RuntimeMetadataReferenceResolver.CreateReferences());
        Assert.DoesNotContain(((PortableExecutableReference)first.EmittedReference).FilePath,
            host.GetHostMetadataAssemblyPaths());
        Assert.Equal("Widget", third.ReturnValue);
    }

    [Fact]
    public async Task RunAsync_ReportsNoReturnValueForUnitSubmission()
    {
        using var state = await RavenScript.RunAsync("let value = 42");

        Assert.False(state.HasReturnValue);
        Assert.Null(state.ReturnValue);
    }

    [Fact]
    public async Task ContinueWithAsync_PreservesAndMutatesVariables()
    {
        using var first = await RavenScript.RunAsync("var value = 40");
        var second = await first.ContinueWithAsync("value = value + 2");

        var originalOut = Console.Out;
        using var writer = new StringWriter();
        try
        {
            Console.SetOut(writer);
            using var third = await second.ContinueWithAsync("System.Console.WriteLine(value)");
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        Assert.Equal("42", writer.ToString().Trim());
    }

    [Fact]
    public async Task ContinueWithAsync_UsesPreviousFunctionsAndTypes()
    {
        using var first = await RavenScript.RunAsync(
            "func twice(value: int) -> int => value * 2\nclass Widget {}");

        var originalOut = Console.Out;
        using var writer = new StringWriter();
        try
        {
            Console.SetOut(writer);
            using var second = await first.ContinueWithAsync(
                "let widget = Widget()\nSystem.Console.WriteLine(widget.GetType().Name)\nSystem.Console.WriteLine(twice(21))");
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        Assert.Equal(["Widget", "42"], writer.ToString().Split(Environment.NewLine, StringSplitOptions.RemoveEmptyEntries));
    }

    [Fact]
    public async Task RunAsync_ThrowsCompilationExceptionForErrors()
    {
        var exception = await Assert.ThrowsAsync<RavenCompilationException>(
            () => RavenScript.RunAsync("missingName + 1"));

        Assert.Contains(
            exception.Diagnostics,
            diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }
}
