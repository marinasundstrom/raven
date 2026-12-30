using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class CompilerPortPatternRegressionTests
{
    [Fact]
    public void UnconstrainedCaseCapturePreservesPresentNull()
    {
        const string source = """
            union Box<T> {
                case Present(T)
                case Empty

                func HasPresentCase() -> bool => self is Present(let value)
            }

            class Probe {
                static func Run() -> bool {
                    let box: Box<string?> = .Present(null)
                    return box.HasPresentCase()
                }
            }
            """;
        Assert.True(Run<bool>(source));
    }

    [Theory]
    [InlineData(null, -1)]
    [InlineData("abc", 3)]
    public void TypedCaptureChecksRuntimeNullEvenWhenParameterIsNonNullable(string? input, int expected)
    {
        const string source = """
            class Probe {
                static func Run(value: string) -> int {
                    if let text: string = value {
                        return text.Length
                    }
                    return -1
                }
            }
            """;
        Assert.Equal(expected, Run<int>(source, input!));
    }

    [Theory]
    [InlineData("match choice", true, "1,2")]
    [InlineData("match choice", false, "3")]
    [InlineData("choice match", true, "1,2")]
    [InlineData("choice match", false, "3")]
    public void IteratorTailMatchYieldsValuesInsteadOfReturningEnumerable(string match, bool choice, string expected)
    {
        var source = $$"""
            import System.Collections.Generic.*
            class Probe {
                static func Run(choice: bool) -> IEnumerable<int> {
                    {{match}} {
                        true => { yield 1; yield 2 }
                        _ => { yield 3 }
                    }
                }
            }
            """;
        Assert.Equal(expected, string.Join(",", Run<IEnumerable<int>>(source, choice)));
    }

    [Theory]
    [InlineData("let snapshots = Dictionary<int, Snapshot>()")]
    [InlineData("let snapshots = Snapshot[](3)")]
    public void IndexedAssignmentEvaluatesKeyBeforeNestedRecordSpread(string storage)
    {
        var source = $$"""
            import System.Collections.Generic.*
            record Snapshot(Frames: int[], Reported: bool)
            class Probe {
                static func Run() -> int {
                    let frames = List<int>()
                    frames.Add(7)
                    {{storage}}
                    func Key() -> int {
                        frames.Add(9)
                        return frames.Count
                    }
                    snapshots[Key()] = Snapshot([...frames], false)
                    frames.Clear()
                    return snapshots[2].Frames[1]
                }
            }
            """;
        Assert.Equal(9, Run<int>(source));
    }

    [Theory]
    [InlineData("holder.Data")]
    [InlineData("holder.Value")]
    [InlineData("destination")]
    public void AssignmentPreservesDestinationAcrossNestedSpread(string target)
    {
        var source = $$"""
            import System.Collections.Generic.*
            record Snapshot(Frames: int[])
            class Holder {
                public field Data: Snapshot = Snapshot([])
                var Value: Snapshot = Snapshot([])
            }
            class Probe {
                static func Store(ref destination: Snapshot) -> int {
                    let holder = Holder()
                    let frames = List<int>()
                    frames.Add(7)
                    {{target}} = Snapshot([...frames])
                    return {{target}}.Frames[0]
                }
                static func Run() -> int {
                    var value = Snapshot([])
                    return Store(ref value)
                }
            }
            """;
        Assert.Equal(7, Run<int>(source));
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

    [Theory]
    [InlineData(true, "yes", 1)]
    [InlineData(false, "yes", 0)]
    [InlineData(false, null, 2)]
    public void StatementMatchArmAllowsConditionalMutationWithIfLet(bool remove, string? text, int expected)
    {
        Assert.Equal(expected, Run<int>(ConditionalMutationSource, remove, text!));
    }

    private const string ConditionalMutationSource = """
            import System.Collections.Generic.*
            class Probe {
                static func Apply(values: HashSet<int>, remove: bool, text: string?) -> unit {
                    match 1 {
                        1 => {
                            if remove {
                                values.RemoveWhere(value => value == 1)
                            } else if let message: string = text {
                                if message.Length > 0 {
                                    values.Clear()
                                }
                            }
                        }
                        _ => { }
                    }
                }
                static func Run(remove: bool, text: string?) -> int {
                    let values = HashSet<int>()
                    values.Add(1)
                    values.Add(2)
                    Apply(values, remove, text)
                    return values.Count
                }
            }
            """;

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DiscardedConditionalPreservesInvocationTypeInfo(bool queryFirst)
    {
        var tree = SyntaxTree.ParseText(ConditionalMutationSource);
        var compilation = Compilation.Create("DiscardedConditional", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single(node =>
            node.Expression is MemberAccessExpressionSyntax { Name: IdentifierNameSyntax { Identifier.ValueText: "RemoveWhere" } });
        if (queryFirst)
            Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(invocation).Type!.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(invocation).Type!.SpecialType);
        Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(invocation).Symbol);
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
