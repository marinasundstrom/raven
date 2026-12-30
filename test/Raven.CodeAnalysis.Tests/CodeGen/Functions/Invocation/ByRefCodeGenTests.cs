using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

public class ByRefCodeGenTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(true, OptimizationLevel.Debug)]
    [InlineData(false, OptimizationLevel.Debug)]
    [InlineData(true, OptimizationLevel.Release)]
    [InlineData(false, OptimizationLevel.Release)]
    public void DotNet_ReferenceAssignmentEvaluatesAddressBeforeConditionalReturn(bool stop, OptimizationLevel optimization)
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static field Calls: int
                static field Values: int[] = [5, 6]

                static func Slot() -> &int {
                    Calls += 1
                    return &Values[Calls - 1]
                }

                static func Run(stop: bool) -> int {
                    *Slot() = {
                        if stop {
                            return 7
                        }
                        42
                    }
                    return Values[0]
                }
            }
            """);
        var compilation = Compilation.Create("IndirectAssignment", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe")!;
        Assert.Equal(stop ? 7 : 42, probe.GetMethod("Run")!.Invoke(null, [stop]));
        Assert.Equal(1, probe.GetField("Calls")!.GetValue(null));
        Assert.Equal(new[] { stop ? 5 : 42, 6 }, (int[])probe.GetField("Values")!.GetValue(null)!);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("return values[Replace(ref values)]", 42)]
    [InlineData("values[Replace(ref values)] = 99; return original[1]", 99)]
    [InlineData("let slot = &values[Replace(ref values)]; slot = 77; return original[1]", 77)]
    public void DotNet_ArrayIndexUsesOriginalReceiver(string statement, int expected)
    {
        AssertWriteThrough($$"""
import System.*

class C {
    private static func Replace(ref values: int[]) -> Index {
        values = [10]
        return ^1
    }

    static func WriteThrough() -> int {
        var values: int[] = [1, 42]
        let original = values
        {{statement}}
    }
}
""", expected);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(true, "handle = *handle + 2")]
    [InlineData(false, "handle = *handle + 2")]
    [InlineData(true, "handle += 2")]
    [InlineData(false, "handle += 2")]
    [InlineData(true, "*handle += 2")]
    [InlineData(false, "*handle += 2")]
    public void ByRefLocal_AssignmentWritesThrough(bool explicitType, string statement)
    {
        var code = $$"""
class C {
    static func WriteThrough() -> int {
        var value = 1
        let handle{{(explicitType ? ": &int" : "")}} = &value
        value = 3;
        {{statement}}
        value
    }
}
""";

        AssertWriteThrough(code, 5);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void CompoundWriteEvaluatesReferenceOnce()
    {
        const string code = """
class C {
    static var Items: int[] = [3, 10]
    static var Calls: int = 0

    static func Slot() -> &int {
        Calls += 1
        return &Items[Calls - 1]
    }

    static func WriteThrough() -> int {
        *Slot() += 2
        return Calls * 100 + Items[0]
    }
}
""";
        AssertWriteThrough(code, 105);
    }

    private static void AssertWriteThrough(string code, int expected)
    {
        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("C", throwOnError: true)!;
        const BindingFlags flags = BindingFlags.Static | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("WriteThrough", flags);
        Assert.NotNull(method);

        var value = (int)method!.Invoke(null, Array.Empty<object>())!;
        Assert.Equal(expected, value);
    }

    [Theory]
    [InlineData("slot: &int", "&value")]
    [InlineData("ref slot: int", "&value")]
    [InlineData("ref slot: int", "ref value")]
    public void ByRefParameter_AssignmentThroughAliasMutatesSource(string parameter, string argument)
    {
        var code = $$"""
class Buffer {
    static func Write({{parameter}}, value: int) -> unit {
        slot = slot + value
    }

    static func Run() -> int {
        var value = 10
        Write({{argument}}, 32)
        value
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
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Buffer", throwOnError: true)!;
        const BindingFlags flags = BindingFlags.Static | BindingFlags.Public | BindingFlags.NonPublic;
        var method = type.GetMethod("Run", flags);
        Assert.NotNull(method);

        var value = (int)method!.Invoke(null, Array.Empty<object>())!;
        Assert.Equal(42, value);
    }

    [Theory]
    [InlineData("int", "10", "32", "32:10")]
    [InlineData("string", "\"first\"", "\"second\"", "second:first")]
    public void GenericByRefParameters_ForwardAndSwapValues(string typeName, string first, string second, string expected)
    {
        var code = $$"""
class Buffer {
    static func Swap<T>(ref left: T, ref right: T) -> () {
        let original = left
        left = right
        right = original
    }

    static func Forward<T>(ref left: T, ref right: T) -> () {
        Swap(ref left, ref right)
    }

    static func Run() -> string {
        var first: {{typeName}} = {{first}}
        var second: {{typeName}} = {{second}}
        Forward(ref first, ref second)
        return first.ToString() + ":" + second.ToString()
    }
}
""";
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("byref-swap", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(references);

        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var method = loaded.Assembly.GetType("Buffer", throwOnError: true)!.GetMethod("Run")!;
        Assert.Equal(expected, method.Invoke(null, null));
    }

}
