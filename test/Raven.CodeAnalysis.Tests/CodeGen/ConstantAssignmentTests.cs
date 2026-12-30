using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ConstantAssignmentTests
{
    [Theory]
    [InlineData("let values = ConcurrentDictionary<int, byte>()", "values[0]", "values[0]")]
    [InlineData("let values: byte[] = [0]", "values[0]", "values[0]")]
    [InlineData("let values: byte[]? = [0]", "values?[0]", "(values!)[0]")]
    [InlineData("let values: ConcurrentDictionary<int, byte>? = ConcurrentDictionary<int, byte>()", "values?[0]", "(values!)[0]")]
    [InlineData("", "input", "input")]
    [InlineData("var value: byte = 0", "value", "value")]
    [InlineData("let holder = Holder()", "holder.Value", "holder.Value")]
    [InlineData("let holder: Holder? = Holder()", "holder?.Value", "holder!.Value")]
    [InlineData("let holder = Holder()", "holder.Data", "holder.Data")]
    [InlineData("let holder: Holder? = Holder()", "holder?.Data", "holder!.Data")]
    public void InRangeIntegerConstantIsConvertedAtTheWrite(string setup, string target, string read)
    {
        var source = $$"""
            import System.Collections.Concurrent.*
            class Holder {
                var Value: byte = 0
                field Data: byte = 0
            }
            class Runner {
                static func Run() -> byte {
                    var input: byte = 0
                    return Assign(ref input)
                }

                private static func Assign(ref input: byte) -> byte {
                    {{setup}}
                    {{target}} = 250 + 5
                    return {{read}}
                }
            }
            """;
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("constant_assignment", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(source)).AddReferences(references);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var run = loaded.Assembly.GetType("Runner", true)!.GetMethod("Run")!;
        Assert.Equal(byte.MaxValue, Assert.IsType<byte>(run.Invoke(null, null)));
    }
}
