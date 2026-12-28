using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen.Functions.Invocation;

[Trait("Target", "DotNet")]
public class ValueTypeReceiverCodeGenTests
{
    [Theory]
    [InlineData(OptimizationLevel.Debug, "Local")]
    [InlineData(OptimizationLevel.Release, "Local")]
    [InlineData(OptimizationLevel.Debug, "Parameter")]
    [InlineData(OptimizationLevel.Release, "Parameter")]
    [InlineData(OptimizationLevel.Debug, "Element")]
    [InlineData(OptimizationLevel.Release, "Element")]
    public void DotNet_ConstrainedCallsPreserveReceiverStorage(OptimizationLevel optimization, string method)
    {
        var tree = SyntaxTree.ParseText("""
            import Raven.CodeAnalysis.Tests.CodeGen.Functions.Invocation.*

            class Harness {
                static func Local<T>(value: T) -> int where T: ReceiverCounter {
                    var counter = value
                    return counter.Next() * 10 + counter.Next()
                }

                static func Parameter<T>(counter: T) -> int where T: ReceiverCounter {
                    return counter.Next() * 10 + counter.Next()
                }

                static func Element<T>(items: T[]) -> int where T: ReceiverCounter {
                    return items[0].Next() * 10 + items[0].Next()
                }
            }
            """);
        MetadataReference[] references =
        [
            .. TestMetadataReferences.Default,
            MetadataReference.CreateFromFile(typeof(ReceiverCounter).Assembly.Location)
        ];
        var compilation = Compilation.Create("ReceiverDispatch", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var run = loaded.Assembly.GetType("Harness")!.GetMethod(method)!;
        MutableReceiverFixture[] values = [new()];
        object argument = method == "Element" ? values : values[0];
        Assert.Equal(12, run.MakeGenericMethod(typeof(MutableReceiverFixture)).Invoke(null, [argument]));
        Assert.Equal(method == "Element" ? 2 : 0, values[0].Value);

        var reference = new ReferenceReceiverFixture();
        object instance = method == "Element" ? new[] { reference } : reference;
        Assert.Equal(12, run.MakeGenericMethod(typeof(ReferenceReceiverFixture)).Invoke(null, [instance]));
        Assert.Equal(2, reference.Value);

        if (method == "Element")
        {
            // An interface array can refer to an array of a more specific class.
            ReceiverCounter[] covariant = new ReferenceReceiverFixture[] { new() };
            Assert.Equal(12, run.MakeGenericMethod(typeof(ReceiverCounter)).Invoke(null, [covariant]));
        }
    }

    [Fact]
    public void MutableStructInstanceMethod_OnLocal_PreservesMutation()
    {
        const string code = """
import Raven.CodeAnalysis.Tests.CodeGen.Functions.Invocation.*

class Harness {
    public static func Run() -> int {
        var counter = MutableReceiverFixture()
        counter.Increment()
        counter.Value
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        MetadataReference[] references =
        [
            .. TestMetadataReferences.Default,
            MetadataReference.CreateFromFile(typeof(MutableReceiverFixture).Assembly.Location)
        ];
        var compilation = Compilation.Create(
                "value_type_receiver_codegen",
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var runMethod = loaded.Assembly
            .GetType("Harness", throwOnError: true)!
            .GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!;

        Assert.Equal(1, runMethod.Invoke(null, null));
    }
}

public interface ReceiverCounter
{
    int Next();
}

public sealed class ReferenceReceiverFixture : ReceiverCounter
{
    public int Value { get; private set; }

    public int Next() => ++Value;
}

public struct MutableReceiverFixture : ReceiverCounter
{
    public MutableReceiverFixture()
    {
        Value = 0;
    }

    public int Value { get; private set; }

    public int Next() => ++Value;

    public void Increment() => Value++;
}
