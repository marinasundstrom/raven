using System.Reflection;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class DisposalIdentityTests
{
    private sealed class IntermediateGenerator(Generator? parent = null) : Generator(parent);

    [Fact]
    public void CleanupSearchCrossesIntermediateGeneratorsAndExcludesTheDestination()
    {
        var tree = SyntaxTree.ParseText("""
            func Run() {
                use stream = System.IO.MemoryStream()
            }
            """);
        var compilation = Compilation.Create("CleanupSearch", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var declaration = tree.GetRoot().DescendantNodes().OfType<VariableDeclarationSyntax>().Single();
        var local = Assert.IsAssignableFrom<LocalSymbol>(
            compilation.GetSemanticModel(tree).GetDeclaredSymbol(Assert.Single(declaration.Declarators)));

        var outer = new Scope(new IntermediateGenerator(), [local]);
        var inner = new Scope(new IntermediateGenerator(outer));
        var start = new IntermediateGenerator(inner);
        Assert.Same(outer, DisposalEmission.FindFirst(start));
        Assert.Null(DisposalEmission.FindFirst(start, outer));
        Assert.Null(DisposalEmission.FindFirst(start, inner));
    }

    [Fact]
    public void ReturnDisposesNestedResourcesInsideOutAfterEvaluatingResult()
    {
        var syntax = SyntaxTree.ParseText("""
            import System.*

            public class Resource(val Id: int) : IDisposable {
                public static var Log: int = 0

                func Dispose() -> () {
                    Log = Log * 10 + Id
                }

                static func Run() -> int {
                    use outer = Resource(1)
                    use middle = Resource(2) in {
                        use inner = Resource(3)
                        return Log
                    }
                }
            }
            """);
        var compilation = Compilation.Create("NestedDisposal", [syntax], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var resource = loaded.Assembly.GetType("Resource")!;
        Assert.Equal(0, resource.GetMethod("Run")!.Invoke(null, null));
        Assert.Equal(321, resource.GetProperty("Log")!.GetValue(null));
    }

    [Theory]
    [InlineData("throw failure", 21)]
    [InlineData("throw Select(failure)", 921)]
    [InlineData("return value ?? throw Select(failure)", 921)]
    public void DotNet_ThrownValueSurvivesCleanup(string exit, int expectedLog)
    {
        var syntax = SyntaxTree.ParseText($$"""
            import System.*

            class Resource(val Id: int) : IDisposable {
                static var Log: int = 0

                func Dispose() -> () {
                    Log = Log * 10 + Id
                }

                private static func Select(error: Exception) -> Exception {
                    Log = Log * 10 + 9
                    return error
                }

                static func Run(failure: Exception, value: string?) -> string {
                    use outer = Resource(1)
                    use inner = Resource(2)
                    {{exit}}
                }
            }
            """);
        var compilation = Compilation.Create("ThrownValue", [syntax], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var resource = loaded.Assembly.GetType("Resource", throwOnError: true)!;
        var failure = new InvalidOperationException();
        var thrown = Assert.Throws<TargetInvocationException>(() =>
            resource.GetMethod("Run")!.Invoke(null, [failure, null]));
        Assert.Same(failure, thrown.InnerException);
        Assert.Equal(expectedLog, resource.GetProperty("Log")!.GetValue(null));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task UseDisposesWithoutCallingOverloadedInequality(bool suspend)
    {
        var syntax = SyntaxTree.ParseText("""
            import System.*
            import System.Threading.Tasks.*

            public class Resource : IDisposable {
                public static var Comparisons: int = 0
                public static var Disposals: int = 0

                static func ==(left: Resource, right: Resource) -> bool => true

                static func !=(left: Resource, right: Resource) -> bool {
                    Comparisons += 1
                    return false
                }

                func Dispose() -> () {
                    Disposals += 1
                }

                static func Run() -> () {
                    use item = Resource()
                }

                static async func RunAsync(gate: Task) -> Task {
                    use item = Resource()
                    await gate
                }
            }
            """);
        var compilation = Compilation.Create("DisposalIdentity", [syntax], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var resource = loaded.Assembly.GetType("Resource")!;
        if (suspend)
        {
            var gate = new TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously);
            var operation = (Task)resource.GetMethod("RunAsync")!.Invoke(null, [gate.Task])!;
            Assert.False(operation.IsCompleted);
            gate.SetResult();
            await operation.WaitAsync(TimeSpan.FromSeconds(10));
        }
        else
        {
            resource.GetMethod("Run")!.Invoke(null, null);
        }

        Assert.Equal(0, resource.GetProperty("Comparisons")!.GetValue(null));
        Assert.Equal(1, resource.GetProperty("Disposals")!.GetValue(null));
    }
}
