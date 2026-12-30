using System.IO;
using System.Text;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class OptionalDebugOutputTests
{
    [Theory]
    [InlineData(OptimizationLevel.Debug, false)]
    [InlineData(OptimizationLevel.Release, false)]
    [InlineData(OptimizationLevel.Debug, true)]
    [InlineData(OptimizationLevel.Release, true)]
    public void SourceChecksumRequiresDebugOutput(OptimizationLevel optimization, bool writePdb)
    {
        var encoding = new TrackingEncoding();
        var tree = SyntaxTree.ParseText("""
            static class Example {
                static func Answer() -> int => 42

                static func Run() -> int {
                    return Answer()
                }
            }
            """, encoding: encoding, path: "Example.rvn");
        var compilation = Compilation.Create("OptionalDebugOutput", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        using var image = new MemoryStream();
        using var symbols = writePdb ? new MemoryStream() : null;
        var result = compilation.Emit(image, symbols);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        Assert.Equal(writePdb, encoding.Used);
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(42, loaded.Assembly.GetType("Example")!.GetMethod("Run")!.Invoke(null, null));
    }

    private sealed class TrackingEncoding : UTF8Encoding
    {
        public bool Used { get; private set; }

        public override byte[] GetBytes(string s)
        {
            Used = true;
            return base.GetBytes(s);
        }
    }
}
