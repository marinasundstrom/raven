using System.Reflection;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

public sealed class StopwatchMacroCodeGenTests
{
    [Fact]
    public void StopwatchMacro_ExecutesBlockStatements()
    {
        var result = InvokeRun("""
            import System.Collections.Generic.*
            import Raven.Macros.*

            class Harness {
                public static func Run() -> int {
                    let values = List<int>()
                    stopwatch! {
                        values.Add(1)
                        values.Add(42)
                    }
                    return values.Count
                }
            }
            """);

        Assert.Equal(2, result);
    }

    [Fact]
    public void StopwatchMacro_MessageTemplate_UsesElapsedTimeAndCallerInterpolation()
    {
        var output = InvokeRun("""
            import System.*
            import Raven.Macros.*

            class Harness {
                public static func Run() -> string {
                    let operation = "Rebuild index"
                    let previous = Console.Out
                    let writer = IO.StringWriter()
                    Console.SetOut(writer)
                    try {
                        stopwatch! "$operation succeeded in {time}" {
                            let value = 42
                        }
                    } finally {
                        Console.SetOut(previous)
                    }
                    return writer.ToString()
                }
            }
            """);

        var message = Assert.IsType<string>(output);
        Assert.StartsWith("Rebuild index succeeded in ", message, StringComparison.Ordinal);
        Assert.DoesNotContain("{time}", message, StringComparison.Ordinal);
    }

    [Fact]
    public void StopwatchMacro_ReportsOrdinaryRavenBlockDiagnostics()
    {
        var syntaxTree = SyntaxTree.ParseText("""
            import Raven.Macros.*

            func Main() -> unit {
                stopwatch! {
                    System.Console.Write(
                }
            }
            """);
        var compilation = CreateCompilation(syntaxTree);

        var bodyStart = syntaxTree.GetText().ToString().IndexOf("System.Console", StringComparison.Ordinal);
        Assert.Contains(compilation.GetDiagnostics(), diagnostic =>
            diagnostic.Severity == DiagnosticSeverity.Error &&
            diagnostic.Location.SourceSpan.Start >= bodyStart);
    }

    [Fact]
    public void StopwatchMacro_WarnsInReleaseCode()
    {
        var syntaxTree = SyntaxTree.ParseText("""
            import Raven.Macros.*

            func Main() -> unit {
                stopwatch! {
                    System.Console.Write("")
                }
            }
            """);
        var compilation = CreateCompilation(
            syntaxTree,
            new CompilationOptions(
                OutputKind.DynamicallyLinkedLibrary,
                optimizationLevel: OptimizationLevel.Release));

        var diagnostic = Assert.Single(
            compilation.GetDiagnostics().Where(static diagnostic =>
                diagnostic.GetMessage().Contains("STOPWATCH002", StringComparison.Ordinal)));

        Assert.Equal(DiagnosticSeverity.Warning, diagnostic.Severity);
    }

    private static object? InvokeRun(string source)
    {
        var syntaxTree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(syntaxTree);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(
            result.Success,
            string.Join(Environment.NewLine, result.Diagnostics.Select(static diagnostic =>
                $"{diagnostic.Location.SourceSpan}: {diagnostic.GetDescription()}")) +
            Environment.NewLine +
            compilation.GetSemanticModel(syntaxTree).GetExpandedRoot().ToFullString());

        using var loaded = TestAssemblyLoader.LoadFromStream(
            peStream,
            [.. TestMetadataReferences.Default]);
        var method = loaded.Assembly
            .GetType("Harness", true)!
            .GetMethod("Run", BindingFlags.Public | BindingFlags.Static);

        return method!.Invoke(null, null);
    }

    private static Compilation CreateCompilation(
        SyntaxTree syntaxTree,
        CompilationOptions? options = null)
        => Compilation.Create(
                "test",
                options ?? new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.DefaultWithRavenMacros);
}
