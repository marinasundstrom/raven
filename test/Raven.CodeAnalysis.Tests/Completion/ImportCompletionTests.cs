using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public class ImportCompletionTests
{
    private static bool TryComplete(string source, out ImmutableArray<CompletionItem> items, bool enableCharKeyword = true)
    {
        var position = source.IndexOf('|');
        var tree = SyntaxTree.ParseText(source.Remove(position, 1), new ParseOptions { EnableCharKeyword = enableCharKeyword });
        var declaration = SyntaxTree.ParseText("""
            namespace Library
            public class @char {}
            public class Choice {}
            public class __import_wildcard {}
            public class Box<T> {}
            public class Box<T, U> {}
            """);
        var compilation = Compilation.Create("test", [tree, declaration],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        return ImportCompletion.TryGet(compilation, tree, position, out items);
    }

    [Theory]
    [InlineData(true, "@char")]
    [InlineData(false, "char")]
    public void UsesImportingTreesKeywordOption(bool enabled, string expected)
    {
        Assert.True(TryComplete("import Library.ch|", out var items, enabled));
        var item = Assert.Single(items, candidate => candidate.Symbol?.Name == "char");
        Assert.Equal(expected, item.DisplayText);
        Assert.Equal(expected, item.InsertionText);
    }

    [Theory]
    [InlineData("import Library.Ch|")]
    [InlineData("import\tLibrary.Ch|")]
    [InlineData("\r\n  import Library.Ch|aff\r\n")]
    [InlineData("\rimport Library.Ch|aff")]
    [InlineData("import Library.|Chaff")]
    public void FiltersOnlyByTextBeforeCaretAndReplacesWholeIdentifier(string code)
    {
        Assert.True(TryComplete(code, out var items));
        var item = Assert.Single(items, i => i.DisplayText == "Choice");
        var start = code.IndexOf('.') + 1;
        Assert.Equal(new TextSpan(start, code.Contains("aff") ? 5 : 2), item.ReplacementSpan);
        Assert.Equal(6, item.CursorOffset);
    }

    [Fact]
    public void WildcardDoesNotHideUserTypeAndGenericAritiesStayDistinct()
    {
        const string source = "import Library.|";
        Assert.True(TryComplete(source, out var items));
        Assert.Equal("*", items[0].DisplayText);
        Assert.All(items, item => Assert.Equal(new TextSpan(source.Length - 1, 0), item.ReplacementSpan));
        Assert.Single(items, i => i.DisplayText == "__import_wildcard");
        Assert.Single(items, i => i.DisplayText == "Box<T>");
        Assert.Single(items, i => i.DisplayText == "Box<T, U>");
    }

    [Theory]
    [InlineData("import System.Environment.|", "SpecialFolder", "GetFolderPath")]
    [InlineData("import System.Math.|", "PI", "Abs")]
    [InlineData("import System.Collections.Generic.Li|", "List<T>", "Dictionary<TKey, TValue>")]
    public void MetadataLookupFiltersMembersAndPreservesLabels(string source, string included, string excluded)
    {
        Assert.True(TryComplete(source, out var items));
        var match = Assert.Single(items, item => item.DisplayText == included);
        Assert.NotNull(match.Symbol);
        Assert.DoesNotContain(items, item => item.DisplayText == excluded);
    }

    [Theory]
    [InlineData("import System.Environment<int>.|")]
    [InlineData("import System<int>.|")]
    [InlineData("import Library.Box<int, int, int>.|")]
    public void ExplicitTypeArgumentsRequireMatchingArity(string source)
    {
        Assert.True(TryComplete(source, out var items));
        Assert.Empty(items);
    }

    [Fact]
    public void UnresolvedReceiverIsHandledWithoutSuggestions()
    {
        Assert.True(TryComplete("import Missing.|", out var items));
        Assert.Empty(items);
    }

    [Theory]
    [InlineData("let x = Library.|")]
    [InlineData("important Library.|")]
    [InlineData("import Library.Choice\nLibrary.|")]
    public void DoesNotHandleOtherContexts(string code)
        => Assert.False(TryComplete(code, out _));
}
