using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class RethrowTests
{
    [Theory]
    [InlineData("")]
    [InlineData(" when enabled")]
    public void BareThrowPreservesCaughtException(string filter)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
                static func Origin(error: System.Exception) { throw error }
                static func Run(error: System.Exception, enabled: bool) {
                    try { Origin(error) }
                    catch (System.Exception caught){{filter}} { throw }
                }
            }
            """);
        var compilation = Compilation.Create("Rethrow", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, compilation.References);
        var original = new OperationCanceledException("original");
        var failure = Assert.Throws<TargetInvocationException>(() =>
            loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!.Invoke(null, [original, true]));
        Assert.Same(original, failure.InnerException);
        Assert.Contains("Origin", failure.InnerException!.StackTrace);
    }
    [Theory]
    [InlineData("func Run() { throw }")]
    [InlineData("func Run() { try {} finally { throw } }")]
    [InlineData("func Run() { try {} catch { func Nested() { throw } } }")]
    [InlineData("func Run() { try {} catch { try {} finally { throw } } }")]
    public void BareThrowRequiresLexicalCatchBody(string source)
    {
        var compilation = Compilation.Create("InvalidRethrow", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV1029");
    }

    [Fact]
    public void RethrowOperationHasNoExceptionOperand()
    {
        var tree = SyntaxTree.ParseText("func Run() { try {} catch { throw } }");
        var compilation = Compilation.Create("RethrowOperation", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var syntax = Assert.Single(tree.GetRoot().DescendantNodes().OfType<ThrowStatementSyntax>());
        var operation = Assert.IsAssignableFrom<Raven.CodeAnalysis.Operations.ThrowOperation>(compilation.GetSemanticModel(tree).GetOperation(syntax));
        Assert.Null(operation.Exception);
    }

    [Theory]
    [InlineData("", false)]
    [InlineData("", true)]
    [InlineData(" when true", false)]
    [InlineData(" (Exception caught) when true", false)]
    public async Task AsyncBareThrowPreservesExceptionAcrossSuspendingCatch(string handler, bool suspendingFinally)
    {
        var rethrow = suspendingFinally ? "try { throw } finally { await Task.Yield() }" : "throw";
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            import System.Threading.Tasks.*
            class Probe {
                [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
                static func Origin(error: Exception) { throw error }
                static async func Run(error: Exception) -> Task {
                    try { Origin(error) }
                    catch{{handler}} {
                        await Task.Yield()
                        {{rethrow}}
                    }
                }
            }
            """);
        var compilation = Compilation.Create("AsyncRethrow", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, compilation.References);
        var original = new InvalidOperationException("original");
        var task = (Task)loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!.Invoke(null, [original])!;
        Assert.Same(original, await Assert.ThrowsAsync<InvalidOperationException>(() => task));
        Assert.Contains("Origin", original.StackTrace);
    }

    [Fact]
    public void NestedCatchAndFinallyKeepOuterExceptionAndRunCleanup()
    {
        var tree = SyntaxTree.ParseText("""
            import System.*
            class Probe {
                static func Run(error: Exception, cleanup: Action) {
                    try { throw error }
                    catch {
                        try { throw Exception("inner") } catch { }
                        try {
                            throw
                        } finally { cleanup() }
                    }
                }
            }
            """);
        var compilation = Compilation.Create("NestedRethrow", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, compilation.References);
        var cleaned = 0;
        Action cleanup = () => cleaned++;
        var original = new InvalidOperationException("original");
        var failure = Assert.Throws<TargetInvocationException>(() =>
            loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!.Invoke(null, [original, cleanup]));
        Assert.Same(original, failure.InnerException);
        Assert.Equal(1, cleaned);
    }

    [Fact]
    public void RethrowDisposesCatchLocalExactlyOnce()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Run(error: System.Exception, cleanup: System.IDisposable) {
                    try { throw error }
                    catch {
                        use resource = cleanup
                        throw
                    }
                }
            }
            """);
        var compilation = Compilation.Create("RethrowDisposal", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, compilation.References);
        var cleanup = new Resource();
        var original = new InvalidOperationException("original");
        var failure = Assert.Throws<TargetInvocationException>(() =>
            loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!.Invoke(null, [original, cleanup]));
        Assert.Same(original, failure.InnerException);
        Assert.Equal(1, cleanup.DisposeCount);
    }

    private sealed class Resource : IDisposable
    {
        public int DisposeCount;
        public void Dispose() => DisposeCount++;
    }

}
