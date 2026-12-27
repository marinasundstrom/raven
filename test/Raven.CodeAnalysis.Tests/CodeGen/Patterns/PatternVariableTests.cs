using System.IO;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

public class PatternVariableTests
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_FailedTypeTestPreservesEarlierClosureCapture()
    {
        const string code = """
            class Probe {
                static func Run(first: object, second: object) -> string {
                    var read: () -> string = () => "missing"
                    for value in [first, second] {
                        if value is string text {
                            read = () => text
                        }
                    }
                    return read()
                }
            }
            """;
        var compilation = Compilation.Create("pattern_capture", [SyntaxTree.ParseText(code)],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, compilation.References);
        var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
        Assert.Equal("first", run.Invoke(null, ["first", 42]));
        Assert.Equal("first", run.Invoke(null, ["first", null]));
        Assert.Equal("second", run.Invoke(null, ["first", "second"]));
        Assert.Equal("missing", run.Invoke(null, [1, 2]));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_LetElsePropertyGuard_ExposesCaptureOnlyAfterMatch()
    {
        const string code = """
class Runner {
    static func Read(input: object) -> int {
        let string { Length: 3 } text = input else {
            return -1
        }
        return text.Length
    }
}
""";
        var compilation = Compilation.Create("let_else_property", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(TestMetadataReferences.Default);

        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, compilation.References);
        var read = loaded.Assembly.GetType("Runner")!.GetMethod("Read")!;
        Assert.Equal(3, read.Invoke(null, ["abc"]));
        Assert.Equal(-1, read.Invoke(null, ["four"]));
        Assert.Equal(-1, read.Invoke(null, [42]));
    }

    [Fact]
    public void LetElseTypedNullablePattern_EmitsSuccessfully()
    {
        var code = """
import System.*

class Program {
    static func Main() -> unit {
        let input: string? = null
        let value: string = input else {
            Console.WriteLine("missing")
            return
        }

        Console.WriteLine(value.Length)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("let_else_nullable", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);

        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));
    }

    [Fact]
    public void PatternVariableInIfCondition_EmitsSuccessfully()
    {
        var code = """
import System.*

class Program {
    static func Main() -> unit {
        let v = if true { 1; } else { 2; }
        if v is int a {
            Console.WriteLine(a)
        }
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(tree)
            .AddReferences(references);

        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));
    }
}
