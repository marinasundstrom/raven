using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ValueCollectionPatternTests
{
    [Theory]
    [InlineData("[0]", false, 0)]
    [InlineData("[1, ..., 4]", false, 1)]
    [InlineData("[0, ..., 4]", true, 15)]
    [InlineData("[_, ..2, ..., 4]", true, 5)]
    [InlineData("[..1, ...let middle, ..1]", true, 234)]
    [InlineData("[..., ..2 let tail]", true, 45)]
    public void IndexablePatternReadsOnlySelectedPositions(string pattern, bool matches, int reads)
    {
        var tree = SyntaxTree.ParseText($$"""
            public class Values {
                var Reads: int = 0

                val Count: int => 5

                val self[index: int]: int {
                    get {
                        Reads = Reads * 10 + index + 1
                        return index
                    }
                }
            }

            public class Probe {
                static func Run() -> int {
                    let values = Values()
                    if values is {{pattern}} {
                        return values.Reads
                    }
                    return -1 - values.Reads
                }
            }
            """);
        var compilation = Compilation.Create("SelectedPositions", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(matches ? reads : -1 - reads, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Theory]
    [InlineData("class", "")]
    [InlineData("struct", "")]
    [InlineData("class", "val Count: int => 0")]
    public void SequencePatternPrefersPublicLength(string kind, string count)
        => AssertRun("if values is [{ Value: string item }] { return item }; return \"none\"", true, $$"""
            public {{kind}} Values {
                val Length: int => 1
                {{count}}
                val self[index: int]: Item => Item("yes")
            }
            """, "Values()");

    [Theory]
    [InlineData("private val Count: int => 1", "val self[index: int]: int => 1")]
    [InlineData("static val Count: int => 1", "val self[index: int]: int => 1")]
    [InlineData("val Count: int => 1", "private val self[index: int]: int => 1")]
    public void SequencePatternRequiresPublicInstanceGetters(string count, string indexer)
    {
        var tree = SyntaxTree.ParseText($$"""
            public class Values {
                {{count}}
                {{indexer}}
            }
            public class Probe {
                static func Run(values: Values) -> bool => values is [1]
            }
            """);
        var compilation = Compilation.Create("InvalidSequence", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV2102");
    }

    [Theory]
    [InlineData("let [{ Value: string item }] = values else { return \"none\" }; return item", true)]
    [InlineData("let [{ Value: string item }] = values else { return \"none\" }; return item", false)]
    [InlineData("if let [{ Value: string item }] = values { return item }; return \"none\"", true)]
    [InlineData("if let [{ Value: string item }] = values { return item }; return \"none\"", false)]
    [InlineData("if let [{ Value: string item }] whole = values { return whole[0].Value as string ?? \"none\" }; return \"none\"", true)]
    [InlineData("if let [{ Value: string item }] whole = values { return whole[0].Value as string ?? \"none\" }; return \"none\"", false)]
    public void ImmutableValueCollectionPatternsPreserveElementsAndWholeValue(string body, bool populated)
        => AssertRun(body, populated);

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IteratorMatchesImmutableValueCollection(bool populated)
        => AssertRun("return Read(values).FirstOrDefault() ?? \"none\"", populated, """
            static func Read(values: ImmutableArray<Item>) -> IEnumerable<string> {
                if let [{ Value: string item }] = values {
                    yield item
                }
            }
            """);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StructWithDirectCountAndIndexerSupportsPatternCapture(bool whole)
        => AssertRun(whole
            ? "let [{ Value: string item }] captured = values else { return \"none\" }; return captured[0].Value as string ?? \"none\""
            : "let [{ Value: string item }] = values else { return \"none\" }; return item",
            true, """
            public struct Values {
                val Count: int => 1
                val self[index: int]: Item => Item("yes")
            }
            """, "Values()");

    [Theory]
    [InlineData("IList", "if values is [{ Value: string item }] { return item }; return \"none\"", true)]
    [InlineData("IList", "if values is [{ Value: string item }] { return item }; return \"none\"", false)]
    [InlineData("IReadOnlyList", "if values is [{ Value: string item }] { return item }; return \"none\"", true)]
    [InlineData("IReadOnlyList", "if values is [{ Value: string item }] { return item }; return \"none\"", false)]
    [InlineData("IList", "let [{ Value: string item }] = values else { return \"none\" }; return item", true)]
    [InlineData("IList", "let [{ Value: string item }] = values else { return \"none\" }; return item", false)]
    [InlineData("IReadOnlyList", "let [{ Value: string item }] = values else { return \"none\" }; return item", true)]
    [InlineData("IReadOnlyList", "let [{ Value: string item }] = values else { return \"none\" }; return item", false)]
    public void InterfaceSequencePatternsUseInheritedCount(string interfaceName, string body, bool populated)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Collections.Generic.*
            public record struct Item(val Value: object?)
            public class Probe {
                static func Run() -> string {
                    let values = List<Item>()
                    {{(populated ? "values.Add(Item(\"yes\"))" : "")}}
                    return Read(values)
                }
                static func Read(values: {{interfaceName}}<Item>) -> string {
                    {{body}}
                }
            }
            """);
        var compilation = Compilation.Create("InterfaceSequencePattern", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(populated ? "yes" : "none", loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    private static void AssertRun(string body, bool populated, string extra = "", string? valueExpression = null)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Collections.Immutable.*
            import System.Collections.Generic.*
            import System.Linq.*
            public record struct Item(val Value: object?)
            public class Probe {
                static func Run() -> string {
                    let values = {{valueExpression ?? (populated ? "ImmutableArray.Create<Item>(Item(\"yes\"))" : "ImmutableArray<Item>.Empty")}}
                    {{body}}
                }
                {{extra}}
            }
            """);
        var compilation = Compilation.Create("ValueCollectionPattern", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(populated ? "yes" : "none", loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
