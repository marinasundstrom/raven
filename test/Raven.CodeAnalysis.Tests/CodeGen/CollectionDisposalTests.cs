using System.Collections;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class CollectionDisposalTests
{
    private sealed class Source<T>(T value, string failure) : IEnumerable<T>, IEnumerator<T>
    {
        private bool _advanced;
        public int Disposals { get; private set; }

        public IEnumerator<T> GetEnumerator() => failure == "acquire" ? throw new InvalidOperationException() : this;
        IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();

        public bool MoveNext()
        {
            if (failure == "advance")
                throw new InvalidOperationException();
            if (_advanced)
                return false;
            _advanced = true;
            return true;
        }

        public T Current => failure == "current" ? throw new InvalidOperationException() : value;
        object? IEnumerator.Current => Current;

        public void Dispose() => Disposals++;
        public void Reset() => throw new NotSupportedException();
    }

    [Theory]
    [InlineData("let values: int[] = [...items]; return values[0]", "")]
    [InlineData("let values: List<int> = [...items]; return values[0]", "")]
    [InlineData("let values = [for x in items => x]; return values[0]", "")]
    [InlineData("let values = [for x in items => 1: x]; return values[1]", "")]
    [InlineData("let values: int[] = [...items]; return values[0]", "acquire")]
    [InlineData("let values: int[] = [...items]; return values[0]", "advance")]
    [InlineData("let values: int[] = [...items]; return values[0]", "current")]
    [InlineData("let values = [for x in items => Fail(x)]; return values[0]", "selector")]
    [InlineData("return Read(1, [...items])", "")]
    [InlineData("let values: int[][] = [[...items]]; return values[0][0]", "")]
    [InlineData("let values: List<int[]> = [[...items]]; return values[0][0]", "")]
    [InlineData("let values: Dictionary<int, int[]> = [1: [...items]]; return values[1][0]", "")]
    [InlineData("let values = [for x in 1..2 => x: [...items]]; return values[1][0]", "")]
    [InlineData("let values = [for x in 1..2 => [...items]]; return values[0][0]", "")]
    [InlineData("let holder = Holder(0, [...items]); return holder.Values[0]", "")]
    [InlineData("let holder = Holder(0, []); holder.Values = [...items]; return holder.Values[0]", "")]
    [InlineData("let holder = Holder(0, []); holder.Data = [...items]; return holder.Data[0]", "")]
    [InlineData("let values: int[][] = [[]]; values[0] = [...items]; return values[0][0]", "")]
    [InlineData("var n = 0; Assign(ref n, [...items]); return n", "")]
    [InlineData("let values = Dictionary<int, int[]>(); values[1] = [...items]; return values[1][0]", "")]
    [InlineData("var n = 0; let values: int[][] = [[]]; values[Next(ref n)] = [...items]; return values[0][0] + n - 1", "")]
    [InlineData("let values: Dictionary<int[], int> = [[...items]: 42]; return values.Count + 41", "")]
    public void DotNetDisposesAcquiredEnumerator(string body, string failure)
    {
        var source = new Source<int>(42, failure);
        if (failure.Length == 0)
            Assert.Equal(42, Run("int", body, source));
        else
            Assert.IsType<InvalidOperationException>(Assert.Throws<TargetInvocationException>(() => Run("int", body, source)).InnerException);

        Assert.Equal(failure == "acquire" ? 0 : 1, source.Disposals);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    public void DotNetDisposesDictionarySpreadEvenWhenAddThrows(int key)
    {
        var source = new Source<KeyValuePair<int, int>>(new(key, 42), "");
        const string body = "let values = [0: 0, ...items]; return values[1]";
        if (key == 0)
            Assert.IsType<ArgumentException>(Assert.Throws<TargetInvocationException>(() => Run("KeyValuePair<int, int>", body, source)).InnerException);
        else
            Assert.Equal(42, Run("KeyValuePair<int, int>", body, source));

        Assert.Equal(1, source.Disposals);
    }

    private static int Run(string element, string body, object source)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            import System.Collections.Generic.*

            class Holder {
                var Values: int[] = []
                public field Data: int[] = []

                init(offset: int, values: int[]) {
                    Values = values
                }
            }

            class Probe {
                static func Next(ref n: int) -> int {
                    n += 1
                    return n - 1
                }

                static func Assign(ref n: int, values: int[]) {
                    n = values[0]
                }

                static func Fail(x: int) -> int => throw InvalidOperationException()
                static func Read(offset: int, values: int[]) -> int => values[0]
                static func Run(items: IEnumerable<{{element}}>) -> int {
                    {{body}}
                }
            }
            """);
        var compilation = Compilation.Create("DisposeCollection", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        return (int)loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, [source])!;
    }
}
