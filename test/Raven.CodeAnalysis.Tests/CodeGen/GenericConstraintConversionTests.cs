using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class GenericConstraintConversionTests(ITestOutputHelper output)
{
    [Fact]
    public void NullableGenericNullTestsPreserveReferenceAndValueSemantics()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Fill<T>(value: T?, candidate: T) -> T? where T: class {
                    var fallback: T? = value
                    fallback ??= candidate
                    return fallback
                }

                static func Missing<T>(value: T?) -> bool where T: class => value is null

                static func Empty<T>(value: T?) -> bool where T: struct => value is null
            }
            """);
        var compilation = Compilation.Create("GenericNullTests", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }

            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Generic null tests must be verifiable.");

            using var image = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            var probe = loaded.Assembly.GetType("Probe")!;
            var fill = probe.GetMethod("Fill")!.MakeGenericMethod(typeof(object));
            var original = new object();
            var candidate = new object();
            Assert.Same(original, fill.Invoke(null, [original, candidate]));
            Assert.Same(candidate, fill.Invoke(null, [null, candidate]));
            var missing = probe.GetMethod("Missing")!.MakeGenericMethod(typeof(object));
            Assert.Equal(true, missing.Invoke(null, [null]));
            Assert.Equal(false, missing.Invoke(null, [original]));
            var empty = probe.GetMethod("Empty")!.MakeGenericMethod(typeof(int));
            Assert.Equal(true, empty.Invoke(null, [null]));
            Assert.Equal(false, empty.Invoke(null, [0]));
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Fact]
    public void ConstrainedAccessorsPreserveClassAndStructReceivers()
    {
        var tree = SyntaxTree.ParseText("""
            import System.IO.*
            import System.Collections.Generic.*

            class Probe {
                static func Increment<T>(box: T) -> int where T: System.Runtime.CompilerServices.StrongBox<int> {
                    box.Value = box.Value + 1
                    return box.Value
                }

                static func Seek<T>(values: List<T>, position: long) -> long where T: Stream {
                    values[0].Position = position
                    return values[0].Position
                }

                static func First<T>(values: T) -> int where T: List<int> => values[0]

                static func Size<T>(value: T) -> int where T: ICollection<int> => value.Count

                static func Update<T>(value: T) -> int where T: IList<int> {
                    value[0] = 42
                    return value[0]
                }
            }
            """);
        var compilation = Compilation.Create("GenericAccessors", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }

            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Generic property and indexer access must be verifiable.");

            using var image = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            var probe = loaded.Assembly.GetType("Probe")!;
            var box = new System.Runtime.CompilerServices.StrongBox<int>(41);
            Assert.Equal(42, probe.GetMethod("Increment")!.MakeGenericMethod(box.GetType()).Invoke(null, [box]));
            Assert.Equal(42, box.Value);
            using var item = new MemoryStream();
            var seek = probe.GetMethod("Seek")!.MakeGenericMethod(typeof(MemoryStream));
            Assert.Equal(7L, seek.Invoke(null, [new List<MemoryStream> { item }, 7L]));
            Assert.Equal(7L, item.Position);
            var list = new List<int> { 7 };
            Assert.Equal(7, probe.GetMethod("First")!.MakeGenericMethod(list.GetType()).Invoke(null, [list]));
            var segment = new ArraySegment<int>([1, 2, 3]);
            Assert.Equal(3, probe.GetMethod("Size")!.MakeGenericMethod(segment.GetType()).Invoke(null, [segment]));
            Assert.Equal(42, probe.GetMethod("Update")!.MakeGenericMethod(segment.GetType()).Invoke(null, [segment]));
            Assert.Equal(42, segment[0]);
        }
        finally
        {
            File.Delete(path);
        }
    }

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
