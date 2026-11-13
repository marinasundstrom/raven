using System;
using System.IO;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class IncrementDecrementTests
{
    [Theory]
    [InlineData("ordinal++", 12)]
    [InlineData("++ordinal", 123)]
    [Trait("Target", "DotNet")]
    public void ConditionalBlockInLambdaPreservesIncrementValue(string increment, int expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            import System.Linq.*
            class Probe {
                static func Run() -> int {
                    var ordinal = 0
                    let items: int[] = [1, 2, 3]
                    let values = items.Select((item, index) => {
                        let result = if item > 0 { {{increment}} } else { -1 }
                        return (Value: item, Ordinal: result)
                    }).ToArray()
                    return values[0].Ordinal * 100 + values[1].Ordinal * 10 + values[2].Ordinal
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("LambdaIncrement", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var emitted = compilation.Emit(stream);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        Assert.Equal(expected, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact]
    public void PrefixIncrement_ReturnsUpdatedValue()
    {
        var code = """
class Foo {
    func Run() -> int {
        var x: int = 1
        var y: int = ++x
        return x * 10 + y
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
        var method = type.GetMethod("Run")!;
        var value = (int)method.Invoke(instance, Array.Empty<object>())!;

        Assert.Equal(22, value);
    }

    [Fact]
    public void PostfixDecrement_ReturnsOriginalThenUpdates()
    {
        var code = """
class Foo {
    func Run() -> int {
        var x: int = 3
        var y: int = x--
        return x * 10 + y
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
        var method = type.GetMethod("Run")!;
        var value = (int)method.Invoke(instance, Array.Empty<object>())!;

        Assert.Equal(23, value);
    }

    [Fact]
    public void PrefixIncrement_OnImplicitInstanceProperty_ReturnsUpdatedValue()
    {
        var code = """
class Counter {
    var value: int = 1

    func Run() -> int {
        var updated: int = ++value
        return value * 10 + updated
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
        var type = assembly.GetType("Counter", true)!;
        var instance = Activator.CreateInstance(type)!;
        var method = type.GetMethod("Run")!;
        var value = (int)method.Invoke(instance, Array.Empty<object>())!;

        Assert.Equal(22, value);
    }

    [Fact]
    public void PostfixDecrement_OnImplicitInstanceProperty_ReturnsOriginalThenUpdates()
    {
        var code = """
class Counter {
    var value: int = 3

    func Run() -> int {
        var original: int = value--
        return value * 10 + original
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
        var type = assembly.GetType("Counter", true)!;
        var instance = Activator.CreateInstance(type)!;
        var method = type.GetMethod("Run")!;
        var value = (int)method.Invoke(instance, Array.Empty<object>())!;

        Assert.Equal(23, value);
    }

}
