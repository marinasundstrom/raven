using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class GenericClosureFieldTests
{
    [Theory]
    [InlineData(typeof(int), 42)]
    [InlineData(typeof(string), "value")]
    public void DotNet_LocalGenericFactoryKeepsOuterAndInnerTypes(Type outer, object value)
    {
        var tree = SyntaxTree.ParseText("""
            import System.*

            public class Probe {
                static func Make<T>(value: T) -> Func<T> {
                    func Capture<U>(item: T, marker: U) -> Func<T> => () => item
                    return Capture<bool>(value, true)
                }
            }
            """);
        var compilation = Compilation.Create("LocalGenericFactory", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var factory = loaded.Assembly.GetType("Probe")!.GetMethod("Make")!.MakeGenericMethod(outer);
        var read = Assert.IsAssignableFrom<Delegate>(factory.Invoke(null, [value]));
        Assert.Equal(value, read.DynamicInvoke());
        Assert.Equal(new[] { outer, typeof(bool) }, read.Target!.GetType().GetGenericArguments());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_OverloadedFactoriesKeepIndependentFrames(bool stringsFirst)
    {
        const string numbers = "static func Read(value: int) -> Func<int> => () => value";
        const string strings = "static func Read(value: string) -> Func<string> => () => value";
        var tree = SyntaxTree.ParseText($$"""
            import System.*

            public class Probe {
                {{(stringsFirst ? strings : numbers)}}
                {{(stringsFirst ? numbers : strings)}}
            }
            """);
        var compilation = Compilation.Create("OverloadedCaptures", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe", throwOnError: true)!;
        var number = Assert.IsType<Func<int>>(probe.GetMethod("Read", [typeof(int)])!.Invoke(null, [42]));
        var text = Assert.IsType<Func<string>>(probe.GetMethod("Read", [typeof(string)])!.Invoke(null, ["hello"]));
        Assert.Equal("hello", text());
        Assert.Equal(42, number());
    }

    [Theory]
    [InlineData("Label")]
    [InlineData("First")]
    public void DotNet_CapturedParametersKeepFieldMetadata(string method)
    {
        var tree = SyntaxTree.ParseText("""
            import System.*

            public class Probe {
                static func Label(value: string?) -> Func<string?> => () => value
                static func First(values: int[3]) -> Func<int> => () => values[0]
            }
            """);
        var compilation = Compilation.Create("CaptureMetadata", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var factory = loaded.Assembly.GetType("Probe")!.GetMethod(method)!;
        if (method == "Label")
        {
            var read = Assert.IsType<Func<string?>>(factory.Invoke(null, [null]));
            Assert.Null(read());
            var field = Assert.Single(read.Target!.GetType().GetFields(), f => f.FieldType == typeof(string));
            Assert.Equal(NullabilityState.Nullable, new NullabilityInfoContext().Create(field).ReadState);
        }
        else
        {
            var read = Assert.IsType<Func<int>>(factory.Invoke(null, [new[] { 42, 0, 0 }]));
            Assert.Equal(42, read());
            var field = Assert.Single(read.Target!.GetType().GetFields(), f => f.FieldType == typeof(int[]));
            var length = Assert.Single(field.CustomAttributes,
                a => a.AttributeType.FullName == "System.Runtime.CompilerServices.FixedLengthArrayAttribute");
            Assert.Equal(3, Assert.Single(length.ConstructorArguments).Value);
        }
    }

    [Fact]
    public void SameShapedGenericDelegatesRetainOwnerAndCapture()
    {
        var tree = SyntaxTree.ParseText("""
            import System.*

            class Probe {
                static func First<T>(seed: T) -> Func<T, T[]> => item => [seed, item]
                static func Last<T>(seed: T) -> Func<T, T[]> => item => [item, seed]
            }
            """);
        var compilation = Compilation.Create("GenericDelegateOwners", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe")!;
        var first = probe.GetMethod("First")!.MakeGenericMethod(typeof(int));
        var last = probe.GetMethod("Last")!.MakeGenericMethod(typeof(string));
        var left = Assert.IsType<Func<int, int[]>>(first.Invoke(null, [1]));
        var right = Assert.IsType<Func<string, string[]>>(last.Invoke(null, ["end"]));
        Assert.Equal(new[] { 1, 2 }, left(2));
        Assert.Equal(new[] { "start", "end" }, right("start"));
    }

    [Theory]
    [InlineData("int", "42")]
    [InlineData("string", "\"value\"")]
    public void GenericMethodSharesCapturedStorageWithCallback(string type, string value)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            public class Probe {
                static func Evaluate<T>(input: T) -> int {
                    var count = 1
                    let read = () => count
                    count = 40
                    return count + read() + 2
                }
                static func Run() -> int => Evaluate<{{type}}>({{value}})
            }
            """);
        var compilation = Compilation.Create("GenericClosureFields", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(82, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact]
    public void GenericMethodSelectorUsesConstructedLambdaSignature()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Generic.*
            import System.Linq.*
            public open class Node { val Value: int => 42 }
            public class Item : Node {}
            public class Probe {
                static func Values<T>(nodes: IEnumerable<T>) -> int[] where T: Node => nodes.Select(x => x.Value).ToArray()
                static func Run() -> int => Values<Item>([Item()])[0]
            }
            """);
        var compilation = Compilation.Create("GenericSelector", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(42, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }


    [Theory]
    [InlineData("int", "42", 42)]
    [InlineData("string", "\"value\"", "value")]
    public void CapturelessGenericSelectorPreservesValueAndReferenceTypes(string type, string value, object expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Collections.Generic.*
            import System.Linq.*
            public class Probe {
                static func Copy<T>(values: IEnumerable<T>) -> T[] => values.Select(x => x).ToArray()
                static func Run() -> {{type}} => Copy<{{type}}>([{{value}}])[0]
            }
            """);
        var compilation = Compilation.Create("GenericIdentitySelector", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(expected, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }


    [Fact]
    public void GenericSelectorInsideGenericTypeKeepsMethodAndTypeParametersDistinct()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Generic.*
            import System.Linq.*
            public class Mapper<TOuter> {
                static func Copy<T>(values: IEnumerable<T>) -> T[] => values.Select(x => x).ToArray()
            }
            public class Probe {
                static func Run() -> string => Mapper<int>.Copy<string>(["value"])[0]
            }
            """);
        var compilation = Compilation.Create("NestedGenericSelector", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal("value", loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

}
