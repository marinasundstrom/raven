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

    [Theory]
    [InlineData(OptimizationLevel.Debug, "Writable", 12)]
    [InlineData(OptimizationLevel.Release, "Writable", 12)]
    [InlineData(OptimizationLevel.Debug, "ReadOnly", 11)]
    [InlineData(OptimizationLevel.Release, "ReadOnly", 11)]
    [InlineData(OptimizationLevel.Debug, "Shared", 12)]
    [InlineData(OptimizationLevel.Release, "Shared", 12)]
    public void DotNet_ConstrainedCallsRespectFieldStorage(OptimizationLevel optimization, string member, int expected)
    {
        var receiver = member == "Shared" ? "ReceiverHolder<T>.Shared" : $"holder.Read().{member}";
        var tree = SyntaxTree.ParseText($$"""
            import Raven.CodeAnalysis.Tests.CodeGen.Functions.Invocation.*

            class Harness {
                static func Run<T>(holder: ReceiverHolder<T>) -> int where T: ReceiverCounter {
                    return {{receiver}}.Next() * 10 + {{receiver}}.Next()
                }
            }
            """);
        MetadataReference[] references =
        [
            .. TestMetadataReferences.Default,
            MetadataReference.CreateFromFile(typeof(ReceiverCounter).Assembly.Location)
        ];
        var compilation = Compilation.Create("FieldReceiverDispatch", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var run = loaded.Assembly.GetType("Harness")!.GetMethod("Run")!;
        ReceiverHolder<MutableReceiverFixture>.Shared = new();
        var holder = new ReceiverHolder<MutableReceiverFixture>(new());
        Assert.Equal(expected, run.MakeGenericMethod(typeof(MutableReceiverFixture)).Invoke(null, [holder]));
        Assert.Equal(member == "Shared" ? 0 : 2, holder.Reads);
        Assert.Equal(member == "Writable" ? 2 : 0, holder.Writable.Value);
        Assert.Equal(0, holder.ReadOnly.Value);
        Assert.Equal(member == "Shared" ? 2 : 0, ReceiverHolder<MutableReceiverFixture>.Shared.Value);

        var reference = new ReferenceReceiverFixture();
        ReceiverHolder<ReferenceReceiverFixture>.Shared = reference;
        var owner = new ReceiverHolder<ReferenceReceiverFixture>(reference);
        Assert.Equal(12, run.MakeGenericMethod(typeof(ReferenceReceiverFixture)).Invoke(null, [owner]));
        Assert.Equal(2, reference.Value);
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

public sealed class ReceiverHolder<T>(T value)
{
    public T Writable = value;
    public readonly T ReadOnly = value;
    public static T Shared = default!;
    public int Reads { get; private set; }

    public ReceiverHolder<T> Read()
    {
        Reads++;
        return this;
    }
}
