using System.IO;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class ValuePropertyAssignmentTests
{
    [Theory]
    [InlineData("var cell = default(Cell<int>)\ncell.Value = 42\nreturn cell.Value")]
    [InlineData("let cells: Cell<int>[] = [default(Cell<int>)]\ncells[0].Value = 42\nreturn cells[0].Value")]
    public void SetterMutatesTheOriginalValueStorage(string body)
    {
        var source = "struct Cell<T> { public var Value: T { get; set; } }\nclass Probe { func Run() -> int {\n" + body + "\n} }";
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("ValueProperties", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(source)).AddReferences(references);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics.Select(d => d.ToString())));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var type = loaded.Assembly.GetType("Probe", true)!;
        var method = type.GetMethod("Run", BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance)!;
        Assert.Equal(42, method.Invoke(Activator.CreateInstance(type), null));
    }

    [Theory]
    [InlineData(OptimizationLevel.Debug, "Property", 42)]
    [InlineData(OptimizationLevel.Release, "Property", 42)]
    [InlineData(OptimizationLevel.Debug, "Indexer", 41)]
    [InlineData(OptimizationLevel.Release, "Indexer", 41)]
    public void DotNet_ConstrainedAccessorsPreserveArrayStorage(OptimizationLevel optimization, string method, int stored)
    {
        var tree = SyntaxTree.ParseText("""
            import Raven.CodeAnalysis.Tests.*

            class Probe {
                static func Property<T>(items: T[]) -> int where T: ReceiverProperties {
                    items[0].Value = 42
                    return items[0].Value
                }

                static func Indexer<T>(items: T[]) -> int where T: ReceiverProperties {
                    items[0][1] = 42
                    return items[0][1]
                }
            }
            """);
        MetadataReference[] references =
        [
            .. TestMetadataReferences.Default,
            MetadataReference.CreateFromFile(typeof(ReceiverProperties).Assembly.Location)
        ];
        var compilation = Compilation.Create("ArrayAccessors", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var run = loaded.Assembly.GetType("Probe")!.GetMethod(method)!;
        ValueReceiverProperties[] values = [new()];
        Assert.Equal(42, run.MakeGenericMethod(typeof(ValueReceiverProperties)).Invoke(null, [values]));
        Assert.Equal(stored, values[0].Value);

        ReceiverProperties[] covariant = new ReferenceReceiverProperties[] { new() };
        Assert.Equal(42, run.MakeGenericMethod(typeof(ReceiverProperties)).Invoke(null, [covariant]));
        Assert.Equal(stored, covariant[0].Value);
    }
}

public interface ReceiverProperties
{
    int Value { get; set; }
    int this[int index] { get; set; }
}

public struct ValueReceiverProperties : ReceiverProperties
{
    public int Value { get; set; }
    public int this[int index] { get => Value + index; set => Value = value - index; }
}

public sealed class ReferenceReceiverProperties : ReceiverProperties
{
    public int Value { get; set; }
    public int this[int index] { get => Value + index; set => Value = value - index; }
}
