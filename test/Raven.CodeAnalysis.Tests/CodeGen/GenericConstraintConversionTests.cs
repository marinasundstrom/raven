using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class GenericConstraintConversionTests(ITestOutputHelper output)
{
    [Fact]
    public void ReferenceConstrainedArgumentsPreserveIdentityAtInterfaceBoundaries()
    {
        var tree = SyntaxTree.ParseText("""
            import System.*

            extension DisposableExtensions for IDisposable {
                func AsDisposable() -> IDisposable => self
            }

            class Probe {
                static func Accept(value: IDisposable) -> IDisposable => value
                static func Pass<T>(values: T[]) -> IDisposable where T: class, IDisposable {
                    let first = values[0]
                    return Accept(first)
                }
                static func ViaExtension<T>(values: T[]) -> IDisposable where T: class, IDisposable {
                    return values[0].AsDisposable()
                }
            }
            """);
        var compilation = Compilation.Create("GenericInterfaceUpcast", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }

            using var image = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            using var item = new MemoryStream();
            foreach (var name in new[] { "Pass", "ViaExtension" })
            {
                var method = loaded.Assembly.GetType("Probe")!.GetMethod(name)!.MakeGenericMethod(typeof(MemoryStream));
                Assert.Same(item, method.Invoke(null, [new[] { item }]));
            }

            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Generic arguments must satisfy the interface parameter contract.");
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Fact]
    public void ClassConstraintUpcasts_PreserveReferenceIdentity()
    {
        var tree = SyntaxTree.ParseText("""
            open class Root {}
            class Node : Root {}
            class Probe {
                static func Up<T>(value: T) -> Root where T: Root => value
                static func Cast<T>(value: T) -> Root where T: Root => (Root)value
                static func Run() -> bool {
                    let node = Node()
                    return System.Object.ReferenceEquals(node, Up(node)) && System.Object.ReferenceEquals(node, Cast(node))
                }
            }
            """);
        var compilation = Compilation.Create("GenericUpcast", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
