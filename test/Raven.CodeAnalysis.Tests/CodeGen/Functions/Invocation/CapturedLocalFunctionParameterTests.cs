using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class CapturedLocalFunctionParameterTests
{
    [Fact]
    public void DotNet_CapturedParameterMetadataKeepsRefAndDefaultOnTheirOwnSlots()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Run() -> int {
                    let seed = 40
                    func Adjust(ref result: int, step: int = 2) {
                        result = seed + step
                    }
                    var result = 0
                    Adjust(ref result)
                    return result
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("CapturedParameterMetadata", [tree], references,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var assembly = loaded.Assembly;
        Assert.Equal(42, assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));

        const BindingFlags flags = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.DeclaredOnly |
            BindingFlags.Static | BindingFlags.Instance;
        var local = Assert.Single(assembly.GetTypes().SelectMany(type => type.GetMethods(flags)),
            method => method.Name.Contains("Adjust", StringComparison.Ordinal));
        var parameters = local.GetParameters();
        var result = parameters[^2];
        Assert.Equal("result", result.Name);
        Assert.Equal(typeof(int).MakeByRefType(), result.ParameterType);
        Assert.False(result.IsOptional);
        var step = parameters[^1];
        Assert.Equal("step", step.Name);
        Assert.Equal(typeof(int), step.ParameterType);
        Assert.True(step.IsOptional);
        Assert.Equal(2, step.DefaultValue);
    }

    [Fact]
    public void InstanceClosureForwardsByRefAndGenericValues()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                func Run<T>(value: T, ref count: int) -> T {
                    func Local(ref number: int) -> T {
                        number += 2
                        return value
                    }
                    return Local(ref count)
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("InstanceCapture", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var type = loaded.Assembly.GetType("Probe")!;
        var run = type.GetMethod("Run")!.MakeGenericMethod(typeof(System.Guid));
        var value = System.Guid.NewGuid();
        object[] arguments = [value, 40];
        Assert.Equal(value, run.Invoke(System.Activator.CreateInstance(type), arguments));
        Assert.Equal(42, arguments[1]);
    }

    [Theory]
    [InlineData("func Local(text: string, count: int) -> string => \"${prefix}:${text}:${count}\"", "Local(\"value\", 42)", "captured:value:42")]
    [InlineData("func Local(text: string = \"default\") -> string => \"${prefix}:${text}\"", "Local()", "captured:default")]
    [InlineData("func Local(ref count: int) -> string { count += 2; return \"${prefix}:${count}\" }", "{ var count = 40; let result = Local(ref count); if count != 42 { return \"wrong\" }; result }", "captured:42")]
    [InlineData("func Local(out count: int) -> string { count = 42; return prefix }", "{ let result = Local(out var count); \"${result}:${count}\" }", "captured:42")]
    public void CapturedLocalFunctionUsesAuthoredParameters(string function, string invocation, string expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            public class Probe {
                static func Run() -> string {
                    let prefix = "captured"
                    {{function}}
                    return {{invocation}}
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("CapturedParameters", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        Assert.Equal(expected, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
