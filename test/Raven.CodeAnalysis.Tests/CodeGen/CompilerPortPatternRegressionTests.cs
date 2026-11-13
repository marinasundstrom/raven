using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class CompilerPortPatternRegressionTests
{
    [Theory]
    [InlineData(true, "1,2")]
    [InlineData(false, "3")]
    public void IteratorTailMatchYieldsValuesInsteadOfReturningEnumerable(bool choice, string expected)
    {
        var source = """
            import System.Collections.Generic.*
            class Probe {
                static func Run(choice: bool) -> IEnumerable<int> {
                    match choice {
                        true => { yield 1; yield 2 }
                        _ => { yield 3 }
                    }
                }
            }
            """;
        Assert.Equal(expected, string.Join(",", Run<IEnumerable<int>>(source, choice)));
    }

    [Fact]
    public void RecordCollectionConstructorAcceptsSpreadInsideCapturedLocalFunction()
    {
        var source = """
            import System.Collections.Immutable.*
            class Probe {
                private abstract record class Value { }
                private record class Flag(Item: bool) : Value
                private record class Items(Elements: ImmutableArray<Value>) : Value
                static func Run() -> int {
                    let elements: Value[] = [Flag(true), Flag(false)]
                    let builder = ImmutableArray.CreateBuilder<Value>()
                    Add()
                    return builder.Count
                    func Add() -> unit {
                        builder.Add(Items([... elements]))
                    }
                }
            }
            """;
        Assert.Equal(1, Run<int>(source));
    }

    private static T Run<T>(string source, params object[] arguments)
    {
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("PatternPortRegression", [SyntaxTree.ParseText(source)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var emitted = compilation.Emit(stream);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var value = loaded.Assembly.GetType("Probe")!.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!.Invoke(null, arguments);
        // Materialize iterator output before disposing the load context.
        if (value is IEnumerable<int> sequence) value = sequence.ToArray();
        return (T)value!;
    }
}
