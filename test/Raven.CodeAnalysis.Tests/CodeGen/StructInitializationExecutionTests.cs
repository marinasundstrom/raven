using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class StructInitializationExecutionTests(ITestOutputHelper output)
{
    [Theory]
    [InlineData("struct")]
    [InlineData("readonly record struct")]
    public void NestedValueConstructorsPreserveFieldsAndVerify(string kind)
    {
        var tree = SyntaxTree.ParseText($$"""
            static class Probe {
                private {{kind}} Rank(val Major: int, val Minor: int) {}
                static func Run() -> int {
                    let rank = Rank(4, 2)
                    return rank.Major * 10 + rank.Minor
                }
            }
            """);
        var compilation = Compilation.Create("StructInit" + Guid.NewGuid().ToString("N"), [tree],
            TestMetadataReferences.Default, CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var path = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N") + ".dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }
            using var image = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            Assert.Equal(42, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "All value constructors must verify, including synthesized copies.");
        }
        finally
        {
            File.Delete(path);
        }
    }
}
