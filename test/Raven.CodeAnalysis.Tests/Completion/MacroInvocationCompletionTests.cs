using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class MacroInvocationCompletionTests
{
    [Theory]
    [InlineData("let x = qu|ery!() { body }", "query", "query", "query")]
    [InlineData("let x = QU|!() { body }", "query", "QU", "query")]
    [InlineData("class Host { #[Ob|s] var Title: string = \"\" }", "Observe", "Obs", "Observe")]
    [InlineData("let x = query!(Di|) { body }", "Dialect", "Di", "Dialect: ")]
    [InlineData("let x = query!(Di|alect: \"sql\") { body }", "Dialect", "Dialect", "Dialect")]
    [InlineData("let x = query!(Di|ff : \"sql\") { body }", "Dialect", "Diff", "Dialect")]
    [InlineData("let x = query!(Dialect: \"sql\", |) { body }", "Optimize", "", "Optimize: ")]
    [InlineData("class Host { #[Observe(No|)] var Title: string = \"\" }", "Notify", "No", "Notify: ")]
    [InlineData("class Host { #[Observe(No|tify: true)] var Title: string = \"\" }", "Notify", "Notify", "Notify")]
    public void ReplacesOnlyTheAuthoredName(string marked, string label, string replaced, string insertion)
    {
        var items = Complete(marked);
        var item = Assert.Single(items, item => item.DisplayText == label);
        var source = marked.Replace("|", "");
        var start = replaced.Length == 0 ? marked.IndexOf('|') : source.IndexOf(replaced, StringComparison.Ordinal);
        Assert.Equal(new TextSpan(start, replaced.Length), item.ReplacementSpan);
        Assert.Equal(insertion, item.InsertionText);
        Assert.Null(item.CursorOffset);
        if (label is "query" or "Observe")
        {
            Assert.IsAssignableFrom<MacroSymbol>(item.Symbol);
            Assert.Contains(label == "query" ? "arguments and a token-tree body" : "attached declaration macro • targets: ", item.Description);
        }
        else
        {
            Assert.Equal(label == "Dialect" ? "macro argument: string" : "macro argument: bool", item.Description);
        }
    }

    [Theory]
    [InlineData("let x = query!(Dialect: \"sql\", |) { body }")]
    [InlineData("let x = query!(Dialect: \"sql\", Di|alect: \"other\") { body }")]
    [InlineData("let x = query!(Dialect: Di|) { body }")]
    [InlineData("let x = query!(value.Di|) { body }")]
    [InlineData("let x = other!(Di|)")]
    [InlineData("let x = ordinary(Di|)")]
    public void OmitsUnavailableArgumentNames(string marked)
        => Assert.DoesNotContain(Complete(marked), item => item.DisplayText == "Dialect");

    [Theory]
    [InlineData("class Host { qu|!(count: 1) {} }", "queryMember", "queryNamespace")]
    [InlineData("qu|! Greeting(Name: string) {}", "queryNamespace", "queryMember")]
    public void DeclarationNamesRespectMacroTargets(string marked, string expected, string excluded)
    {
        var items = Complete(marked);
        var item = Assert.Single(items, item => item.DisplayText == expected);
        Assert.Equal(expected, item.InsertionText);
        Assert.Equal(new TextSpan(marked.IndexOf('|') - 2, 2), item.ReplacementSpan);
        Assert.DoesNotContain(items, item => item.DisplayText == excluded || item.DisplayText == "query");
    }

    [Fact]
    public void MemberArgumentPreservesExistingColon()
    {
        var item = Assert.Single(Complete("class Host { queryMember!(co|unt: 1) {} }"), item => item.DisplayText == "count");
        Assert.Equal("count", item.InsertionText);
    }

    [Fact]
    public void BareHashCreatesAttachedArgumentList()
    {
        var item = Assert.Single(Complete("class Host {\n    #|\n    var Title: string = \"\"\n}"), item => item.DisplayText == "Observe");
        Assert.Equal("[Observe()]", item.InsertionText);
        Assert.Equal("[Observe(".Length, item.CursorOffset);
        Assert.Equal(0, item.ReplacementSpan.Length);
    }

    private static IReadOnlyList<CompletionItem> Complete(string marked)
    {
        var position = marked.IndexOf('|');
        var tree = SyntaxTree.ParseText(marked.Remove(position, 1));
        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddMacroReferences(new MacroReference(new Query()), new MacroReference(new Observe()),
                new MacroReference(new Declaration("queryMember", MacroInvocationTargets.TypeMember)),
                new MacroReference(new Declaration("queryNamespace", MacroInvocationTargets.NamespaceMember)));

        var token = tree.GetRoot().FindToken(position - 1);
        var items = new List<CompletionItem>();
        var exclusive = MacroInvocationCompletion.AddCompletions(compilation, tree, token, position, items);
        Assert.Equal(items.Any(item => item.Symbol is MacroSymbol), exclusive);
        return items;
    }

    private sealed class Query : IMacroDefinition
    {
        public string Namespace => string.Empty;
        public string Name => "query";

        public FreestandingMacroExpansionResult Expand(string Dialect, bool Optimize, TokenTreeMacroContext context)
            => FreestandingMacroExpansionResult.Empty;
    }

    private sealed class Declaration(string name, MacroInvocationTargets targets) : IMacroDefinition
    {
        public string Namespace => string.Empty;
        public string Name => name;
        public MacroInvocationTargets InvocationTargets => targets;

        public FreestandingMacroExpansionResult Expand(int count, TokenTreeMacroContext context)
            => FreestandingMacroExpansionResult.Empty;
    }

    private sealed class Observe : IMacroDefinition
    {
        public string Namespace => string.Empty;
        public string Name => "Observe";

        public MacroExpansionResult Expand(bool Notify, AttachedMacroContext context) => MacroExpansionResult.Empty;
    }
}
