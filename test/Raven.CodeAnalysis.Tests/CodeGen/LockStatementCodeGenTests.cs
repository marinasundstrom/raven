using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

public class LockStatementCodeGenTests
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_LockEvaluatesGateOnceAndReleasesOnReturn()
    {
        const string code = """
            import System.*
            import System.Threading.*

            func GetGate(gate: Object) -> Object {
                Console.WriteLine("gate")
                return gate
            }

            func Check(gate: Object) -> bool {
                lock GetGate(gate) {
                    return Monitor.IsEntered(gate)
                }
            }

            func Main() {
                let gate = Object()
                Console.WriteLine(Check(gate))
                Console.WriteLine(Monitor.IsEntered(gate))
            }
            """;

        Assert.Equal(["gate", "True", "False"], CompileAndRun(code));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_MissingMonitorMethodsReportAtLockKeywordBeforeEmission()
    {
        const string code = "func Main() { lock System.Object() {} }";
        // A source definition takes precedence over any forwarded framework type.
        var monitor = SyntaxTree.ParseText("namespace System.Threading\npublic class Monitor {}");
        var compilation = Compilation.Create("lock-missing")
            .AddSyntaxTrees(monitor, SyntaxTree.ParseText(code))
            .AddReferences(TestMetadataReferences.Default);

        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAVT008", diagnostic.Id);
        Assert.Equal("lock", code.Substring(diagnostic.Location.SourceSpan.Start, diagnostic.Location.SourceSpan.Length));
        using var output = new MemoryStream();
        Assert.False(compilation.Emit(output).Success);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void LockStatement_HoldsAndReleasesMonitorWhenBodyThrows()
    {
        const string code = """
import System.*
import System.Threading.*

func Main() {
    let gate = Object()

    try {
        lock gate {
            Console.WriteLine(Monitor.IsEntered(gate))
            throw InvalidOperationException("boom")
        }
    } catch (Exception) {
    }

    Console.WriteLine(Monitor.IsEntered(gate))
}
""";

        Assert.Equal(["True", "False"], CompileAndRun(code));
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void LockStatement_RejectsValueTypeExpression()
    {
        const string code = """
func Main() {
    lock 42 {
    }
}
""";

        var compilation = Compilation.Create("lock-value")
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(TestMetadataReferences.Default);

        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        diagnostic.Descriptor.ShouldBe(CompilerDiagnostics.LockExpressionMustBeReferenceType);
    }

    private static string[] CompileAndRun(string code)
    {
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create(
                "lock-runtime",
                new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var entryPoint = loaded.Assembly.EntryPoint!;
        var originalOut = Console.Out;
        using var writer = new StringWriter();

        try
        {
            Console.SetOut(writer);
            entryPoint.Invoke(null, null);
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        return writer.ToString().Split(
            Environment.NewLine,
            StringSplitOptions.RemoveEmptyEntries);
    }
}
