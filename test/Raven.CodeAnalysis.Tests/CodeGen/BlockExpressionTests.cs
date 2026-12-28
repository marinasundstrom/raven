using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class BlockExpressionTests
{
    [Fact]
    public void IfExpression_WithBlockExpressionBranch_EmitsAndRuns()
    {
        var code = """
class Foo {
    func Run(flag: bool, w: int) -> object {
        let y = if flag { 40 + w } else { 10 }
        return y
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        var method = type.GetMethod("Run")!;
        var value = method.Invoke(instance, new object[] { false, 0 });
        Assert.Equal(10, value);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetIfExpressionEvaluatesSelectedBlockAndDisposesAfterFallback()
    {
        var tree = SyntaxTree.ParseText("""
            import System.*

            class Resource : IDisposable {
                static var Steps: string = ""

                func Dispose() -> unit {
                    Steps = Steps + "dispose "
                }
            }

            public class Probe {
                static func Gate() -> bool {
                    Resource.Steps = Resource.Steps + "gate "
                    return true
                }

                static func Read(input: int?) -> int? {
                    Resource.Steps = Resource.Steps + "read "
                    return input
                }

                static func Fallback() -> int {
                    Resource.Steps = Resource.Steps + "fallback "
                    return 7
                }

                static func Choose(enabled: bool, input: int?) -> int {
                    Resource.Steps = ""
                    let result = if ((enabled && Gate())) {
                        use resource = Resource()
                        Read(input) ?? Fallback()
                    } else {
                        5
                    }
                    return result
                }

                static func Run(enabled: bool, input: int?) -> string {
                    let result = Choose(enabled, input)
                    return Resource.Steps + result.ToString()
                }
            }
            """);
        var compilation = Compilation.Create("ConditionalBlock", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.CreateDelegate<Func<bool, int?, string>>();

        Assert.Equal("5", run(false, null));
        Assert.Equal("gate read dispose 0", run(true, 0));
        Assert.Equal("gate read fallback dispose 7", run(true, null));
    }
}
