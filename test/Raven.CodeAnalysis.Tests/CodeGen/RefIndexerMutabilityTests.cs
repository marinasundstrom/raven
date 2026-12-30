using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class RefIndexerMutabilityTests
{
    [Theory]
    [InlineData("let values: System.Span<int> = [1, 2]", "values[0] = 42", "values[0]")]
    [InlineData("let values: System.Span<int> = stackalloc int[2]", "values[0] = 42", "values[0]")]
    [InlineData("let values = Raven.CodeAnalysis.Tests.WritableRefIndexer()", "values[0] = 42", "values[0]")]
    [InlineData("let values: System.Span<int> = [40, 2]", "values[0] += 2", "values[0]")]
    [InlineData("let values = Raven.CodeAnalysis.Tests.WritableRefIndexer()", "values[0] += 42", "values[0]")]
    [InlineData("let values = Raven.CodeAnalysis.Tests.CountedRefIndexer()", "values[0] += 2", "values.Result")]
    public void ReadonlyReceiverMayReturnWritableReference(string declaration, string assignment, string resultExpression)
    {
        var compilation = Create($"class Probe {{ static func Run() -> int {{ {declaration}\n{assignment}\nreturn {resultExpression} }} }}");
        AssertRuns(compilation);
    }

    [Theory]
    [InlineData("let values: System.ReadOnlySpan<int> = [1, 2]", "=")]
    [InlineData("let values: System.ReadOnlySpan<int> = [1, 2]", "+=")]
    [InlineData("let values = Raven.CodeAnalysis.Tests.ReadonlyRefIndexer()", "=")]
    [InlineData("let values = Raven.CodeAnalysis.Tests.ReadonlyRefIndexer()", "+=")]
    public void ReadonlyReturnedReferenceRejectsAssignment(string declaration, string op)
    {
        var compilation = Create($"class Probe {{ static func Run() {{ {declaration}\nvalues[0] {op} 42 }} }}");
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0131");
    }

    [Theory]
    [InlineData("values[0]++", 40, 41)]
    [InlineData("++values[0]", 41, 41)]
    [InlineData("values[0]--", 40, 39)]
    [InlineData("--values[0]", 39, 39)]
    public void IncrementEvaluatesWritableReferenceOnce(string operation, int expected, int stored)
    {
        AssertRuns(Create($$"""
            class Probe {
                static func Run() -> int {
                    let values = Raven.CodeAnalysis.Tests.CountedRefIndexer()
                    let result = {{operation}}
                    return if result == {{expected}} && values.Result == {{stored}} then 42 else -1
                }
            }
            """));
    }

    [Theory]
    [InlineData("++values[0]")]
    [InlineData("values[0]--")]
    public void IncrementRejectsReadonlyReference(string operation)
    {
        var compilation = Create($$"""
            class Probe {
                static func Run() {
                    let values = Raven.CodeAnalysis.Tests.ReadonlyRefIndexer()
                    {{operation}}
                }
            }
            """);
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0131", error.Id);
    }

    [Fact]
    public void NullCoalescingCapturesReferenceOncePerAccessAndSkipsSecondValue()
    {
        var compilation = Create("""
            class Probe {
                static func Run() -> int {
                    let values = Raven.CodeAnalysis.Tests.NullableRefIndexer()
                    values[0] ??= "filled"
                    values[0] ??= throw System.Exception()
                    return values.Result
                }
            }
            """);
        AssertRuns(compilation);
    }

    private static void AssertRuns(Compilation compilation)
    {
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(42, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    private static Compilation Create(string source)
        => Compilation.Create("RefIndexerMutability", [SyntaxTree.ParseText(source)],
            TestMetadataReferences.Default.Append(MetadataReference.CreateFromFile(typeof(WritableRefIndexer).Assembly.Location)).ToArray(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
}

public readonly struct WritableRefIndexer
{
    private readonly int[] _values;

    public WritableRefIndexer() => _values = new int[1];

    public ref int this[int index] => ref _values[index];
}

public sealed class ReadonlyRefIndexer
{
    private readonly int[] _values = new int[1];

    public ref readonly int this[int index] => ref _values[index];
}

public sealed class CountedRefIndexer
{
    private int _value = 40;
    private int _calls;

    public int Result => _calls == 1 ? _value : -1;

    public ref int this[int index]
    {
        get
        {
            _calls++;
            return ref _value;
        }
    }
}

public sealed class NullableRefIndexer
{
    private string? _value;
    private int _calls;

    public int Result => _calls == 2 && _value == "filled" ? 42 : -1;

    public ref string? this[int index]
    {
        get
        {
            _calls++;
            return ref _value;
        }
    }
}
