using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ConstructorClosureExecutionTests(ITestOutputHelper output)
{
    [Fact]
    public void ConstructorLocalFunctionCapturesInitializedReceiverAndArgument()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                private readonly field offset: int = 2
                private readonly field answer: int

                init(value: int) {
                    answer = Read()

                    func Read() -> int => offset + value
                }

                static func Run() -> int => Probe(40).answer
            }
            """);
        VerifyCapture(tree);
    }

    [Theory]
    [InlineData(OptimizationLevel.Debug)]
    [InlineData(OptimizationLevel.Release)]
    public void ConstructorInitializesReadonlyPropertyBeforeDeferredReceiverRead(OptimizationLevel optimization)
    {
        var tree = SyntaxTree.ParseText("""
            import System.*

            class Probe {
                val Answer: int { get; }
                private readonly field deferred: Lazy<int>

                init(value: int) {
                    Answer = value
                    deferred = Lazy<int>(func() => self.Answer)
                }

                static func Run() -> int => Probe(42).deferred.Value
            }
            """);
        VerifyCapture(tree, optimization);
    }

    private void VerifyCapture(SyntaxTree tree, OptimizationLevel optimization = OptimizationLevel.Debug)
    {
        var compilation = Compilation.Create("ConstructorCapture" + Guid.NewGuid().ToString("N"), [tree],
            TestMetadataReferences.Default, CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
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
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Constructor writes and captured receiver reads must be verifiable.");
        }
        finally
        {
            File.Delete(path);
        }
    }
}
