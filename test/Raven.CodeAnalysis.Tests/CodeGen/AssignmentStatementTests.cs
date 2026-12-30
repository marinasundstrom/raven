using System.IO;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class AssignmentStatementTests
{
    [Fact]
    public void AssignmentStatement_EmitsAndRuns()
    {
        var code = """
class Foo {
    func Run() -> int {
        var x: int = 0
        x = 42
        return x
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics.Select(d => d.ToString())));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("Run", flags);
        Assert.NotNull(method);
        var value = (int)method!.Invoke(instance, Array.Empty<object>())!;
        Assert.Equal(42, value);
    }

    [Fact]
    public void DiscardAssignment_UnitReturningInvocation_DoesNotThrow()
    {
        var code = """
class Foo {
    func Run() -> unit {
        _ = System.Console.WriteLine("discard")
        return ()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics.Select(d => d.ToString())));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("Run", flags);
        Assert.NotNull(method);

        var returnValue = method!.Invoke(instance, Array.Empty<object?>());
        Assert.Null(returnValue);
    }

    [Fact]
    public void DiscardLetBinding_UnitReturningInvocation_DoesNotThrow()
    {
        var code = """
class Foo {
    func Run() -> unit {
        let _ = System.Console.WriteLine("discard")
        return ()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics.Select(d => d.ToString())));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("Run", flags);
        Assert.NotNull(method);

        var returnValue = method!.Invoke(instance, Array.Empty<object?>());
        Assert.Null(returnValue);
    }

    [Theory]
    [InlineData("let _ = Step(1), item = Step(2), _ = Step(3)", 1232)]
    [InlineData("val item = Step(1), _ = Step(2), _ = Step(3)", 1231)]
    [Trait("Target", "DotNet")]
    public void MixedDiscardDeclarationsEvaluateEveryInitializerInOrder(string declaration, int expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                var log: int = 0

                func Step(value: int) -> int {
                    log = log * 10 + value
                    return value
                }

                func Run() -> int {
                    {{declaration}}
                    return log * 10 + item
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("DiscardOrder", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(references);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var type = loaded.Assembly.GetType("Probe", throwOnError: true)!;
        Assert.Equal(expected, type.GetMethod("Run")!.Invoke(Activator.CreateInstance(type), null));
    }

    [Fact]
    public void DiscardLetBinding_DoesNotDeclareSymbol()
    {
        var code = """
class Foo {
    func Run() -> unit {
        let _ = 42
        return ()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        var model = compilation.GetSemanticModel(syntaxTree);
        var declarator = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single();

        Assert.Null(model.GetDeclaredSymbol(declarator));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("int[]", typeof(int[]))]
    [InlineData("List<int>", typeof(List<int>))]
    [InlineData("ImmutableList<int>", typeof(System.Collections.Immutable.ImmutableList<int>))]
    [InlineData("ImmutableArray<int>", typeof(System.Collections.Immutable.ImmutableArray<int>))]
    public void DotNetSequenceRestPreservesCollectionTypeAndContents(string collection, Type expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Collections.Generic.*
            import System.Collections.Immutable.*

            public class Probe {
                static func Slice(values: {{collection}}) -> object {
                    let [_, ..middle, _] = values
                    return middle
                }

                static func Empty() -> object => Slice([1, 4])
                static func Pair() -> object => Slice([1, 2, 3, 4])
            }
            """);
        var compilation = Compilation.Create("SequenceRest", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe")!;

        IEnumerable<int> Read(string method)
        {
            var value = probe.GetMethod(method)!.Invoke(null, null);
            Assert.IsType(expected, value);
            return Assert.IsAssignableFrom<IEnumerable<int>>(value);
        }

        Assert.Empty(Read("Empty"));
        Assert.Equal(new[] { 2, 3 }, Read("Pair"));
    }

    [Fact]
    public void CollectionPatternDeclaration_WithMiddleRest_EmitsAndRuns()
    {
        var code = """
class Foo {
    func Run() -> int {
        let values: int[] = [1, 2, 3, 4]
        let [first, ..middle, last] = values
        return first + middle[0] + last
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics.Select(d => d.ToString())));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("Run", flags);
        Assert.NotNull(method);
        var value = (int)method!.Invoke(instance, Array.Empty<object>())!;
        Assert.Equal(7, value);
    }

    [Fact]
    public void CollectionPatternDeclaration_WithMiddleRest_OnList_EmitsAndRuns()
    {
        var code = """
import System.Collections.Generic.*

class Foo {
    func Run() -> int {
        let values: List<int> = [1, 2, 3, 4]
        let [first, ..middle, last] = values
        return first + middle[0] + last
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics.Select(d => d.ToString())));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("Run", flags);
        Assert.NotNull(method);
        var value = (int)method!.Invoke(instance, Array.Empty<object>())!;
        Assert.Equal(7, value);
    }

    [Fact]
    public void CollectionPatternDeclaration_WithMiddleRest_OnImmutableArray_EmitsAndRuns()
    {
        var code = """
import System.Collections.Immutable.*

class Foo {
    func Run() -> int {
        let values: ImmutableArray<int> = [1, 2, 3, 4]
        let [first, ..middle, last] = values
        return first + middle[0] + last
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics.Select(d => d.ToString())));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("Run", flags);
        Assert.NotNull(method);
        var value = (int)method!.Invoke(instance, Array.Empty<object>())!;
        Assert.Equal(7, value);
    }

    [Fact]
    public void CollectionPatternDeclaration_WithFixedSegment_EmitsAndRuns()
    {
        var code = """
class Foo {
    func Run() -> int {
        let values: int[] = [1, 2, 3]
        let [..2 start, tail] = values
        return start[0] + start[1] + tail
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics.Select(d => d.ToString())));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("Run", flags);
        Assert.NotNull(method);
        var value = (int)method!.Invoke(instance, Array.Empty<object>())!;
        Assert.Equal(6, value);
    }

    [Fact]
    public void StringPatternDeclaration_WithFixedSegment_EmitsAndRuns()
    {
        var code = """
class Foo {
    func Run() -> string {
        let text = "rune"
        let [first, ..2 middle, last] = text
        return first.ToString() + ":" + middle + ":" + last.ToString()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics.Select(d => d.ToString())));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("Run", flags);
        Assert.NotNull(method);
        var value = (string)method!.Invoke(instance, Array.Empty<object>())!;
        Assert.Equal("r:un:e", value);
    }
}
