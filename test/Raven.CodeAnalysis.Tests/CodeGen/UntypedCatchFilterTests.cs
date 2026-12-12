using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

public sealed class UntypedCatchFilterTests(ITestOutputHelper output)
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData(true, 1)]
    [InlineData(false, 2)]
    public void DotNet_UntypedCatchEvaluatesGuardBeforeHandlingException(bool enabled, int expected)
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Run(enabled: bool) -> int {
                    try { throw System.Exception() }
                    catch when enabled { return 1 }
                    catch { return 2 }
                }
            }
            """);
        var compilation = Compilation.Create("CatchGuard", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, compilation.References);
        Assert.Equal(expected, loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!.Invoke(null, [enabled]));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_FilterEntrySupportsTypedAndUntypedGuards()
    {
        var tree = SyntaxTree.ParseText("""
            import System.*

            class Probe {
                static func Run(error: Exception, enabled: bool) -> string {
                    try {
                        throw error
                    } catch (InvalidOperationException ex) when ex.Message == "match" {
                        return ex.Message
                    } catch when enabled {
                        return "fallback"
                    } catch {
                        return "unhandled"
                    }
                }
            }
            """);
        var compilation = Compilation.Create("FilterEntry" + Guid.NewGuid().ToString("N"), [tree],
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
            var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
            Assert.Equal("match", run.Invoke(null, [new InvalidOperationException("match"), false]));
            Assert.Equal("fallback", run.Invoke(null, [new Exception("match"), true]));
            Assert.Equal("unhandled", run.Invoke(null, [new InvalidOperationException("other"), false]));
            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Exception filter entry must be verifiable.");
        }
        finally
        {
            File.Delete(path);
        }
    }
}
