using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NullableConversionExecutionTests
{
    [Fact]
    public void NullableLocalInitializersPreserveGenericValuesAndNull()
    {
        var tree = SyntaxTree.ParseText("""
            class Runner {
                static func Run<T>(value: T, present: bool) -> T? where T: struct {
                    let some: T? = value
                    let empty: T? = null
                    let copy: T? = some
                    return if present then copy else empty
                }
            }
            """);
        var compilation = Compilation.Create("NullableLocalInitializers", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var run = loaded.Assembly.GetType("Runner")!.GetMethod("Run")!.MakeGenericMethod(typeof(Guid));
        var value = Guid.NewGuid();
        Assert.Equal(value, run.Invoke(null, [value, true]));
        Assert.Null(run.Invoke(null, [value, false]));
    }

    [Fact]
    public void LiftedSourceStructConversionInvokesOperatorOnlyForPresentValues()
    {
        var tree = SyntaxTree.ParseText("""
            public struct Measure(val Value: int) {
                public static var Calls: int = 0

                public static func implicit(value: Measure) -> int {
                    Calls += 1
                    return value.Value
                }
            }

            public class Runner {
                public static func Run(value: Measure?) -> int? => value
            }
            """);
        var compilation = Compilation.Create("LiftedSourceStruct", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var measure = loaded.Assembly.GetType("Measure")!;
        var calls = measure.GetProperty("Calls")!;
        var run = loaded.Assembly.GetType("Runner")!.GetMethod("Run")!;
        Assert.Null(run.Invoke(null, [null]));
        Assert.Equal(0, calls.GetValue(null));
        Assert.Equal(42, run.Invoke(null, [Activator.CreateInstance(measure, 42)]));
        Assert.Equal(1, calls.GetValue(null));
    }
}
