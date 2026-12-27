using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class GenericFrameTests
{
    [Fact]
    public void DotNet_LocalFunctionConstraintReferencesTheLiftedOuterSlot()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Outer<T>(value: T) -> T where T: System.IComparable<T> {
                    func Inner<U>(item: T, other: U) -> T where U: System.IComparable<T> => item
                    return Inner<T>(value, value)
                }
            }
            """);
        var compilation = Compilation.Create("GenericLocalConstraints", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe", true)!;
        var inner = Assert.Single(probe.GetMethods(System.Reflection.BindingFlags.NonPublic |
            System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static),
            method => method.Name.Contains("Inner", StringComparison.Ordinal));
        var slots = inner.GetGenericArguments();
        Assert.Equal(2, slots.Length);
        Assert.Equal(slots[0], inner.ReturnType);
        Assert.Equal(slots[0], inner.GetParameters()[0].ParameterType);
        Assert.Equal(slots[1], inner.GetParameters()[1].ParameterType);
        Assert.Equal(typeof(IComparable<>).MakeGenericType(slots[0]), Assert.Single(slots[1].GetGenericParameterConstraints()));
        Assert.Equal(42, inner.MakeGenericMethod(typeof(int), typeof(int)).Invoke(null, [42, 0]));
    }

    [Theory]
    [InlineData("static func Create<T>(seed: T) -> () -> T { func Make(arg: T) -> () -> T { var value = arg; func Read() -> T => value; return Read }; return Make(seed) }", "Create<int>(42)()")]
    [InlineData("static func Create<T>(seed: T) -> () -> T { func Make() -> () -> T { var value = seed; func Read() -> T => value; return Read }; return Make() }", "Create<int>(42)()")]
    [InlineData("static func Create(seed: int) -> () -> int { func Make<T>(arg: T) -> () -> int { var value = arg; func Read() -> int => if value is int v { v + seed } else { seed }; return Read }; return Make<int>(40) }", "Create(2)()")]
    [InlineData("static func Create<T>(outer: T) -> () -> int { func Make<U>(inner: U) -> () -> int { var value = inner; func Read() -> int => if value is int n && outer is string text { n + text.Length } else { 0 }; return Read }; return Make<int>(40) }", "Create<string>(\"ok\")()")]
    [InlineData("static func Create<T>(outer: T) -> () -> int { func Make<U>(first: T, second: U) -> () -> int { func Read() -> int => if first is string text && second is int n { n + text.Length } else { 0 }; return Read }; return Make<int>(outer, 40) }", "Create<string>(\"ok\")()")]
    public void DotNet_NestedGenericFramesPreserveRuntimeType(string method, string call)
    {
        var tree = SyntaxTree.ParseText($"class Probe {{ {method}; static func Run() -> int => {call} }}");
        var compilation = Compilation.Create("GenericFrames", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(42, loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!.Invoke(null, null));
    }
}
