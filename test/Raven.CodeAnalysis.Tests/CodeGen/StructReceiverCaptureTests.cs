using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

public sealed class StructReceiverCaptureTests(ITestOutputHelper output)
{
    private readonly ITestOutputHelper _output = output;

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(OptimizationLevel.Debug)]
    [InlineData(OptimizationLevel.Release)]
    public void LambdaCopiesStructReceiverBeforeItEscapes(OptimizationLevel optimization)
    {
        var tree = SyntaxTree.ParseText("""
            import System.*

            struct Counter {
                field Value: int

                func Capture() -> Func<int> => () => self.Value
            }

            static class Entry {
                static func Make() -> Func<int> {
                    var counter = Counter()
                    counter.Value = 42
                    let read = counter.Capture()
                    counter.Value = 0
                    return read
                }
            }
            """);
        var compilation = Compilation.Create("StructReceiverCapture", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        var path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }

            if (IlVerifyTestHelper.TryResolve(_output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Struct receiver capture failed IL verification.");

            using var image = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            var make = loaded.Assembly.GetType("Entry")!.GetMethod("Make")!.CreateDelegate<Func<Func<int>>>();
            var read = make();
            Assert.Equal(42, read());
        }
        finally
        {
            File.Delete(path);
        }
    }
}
