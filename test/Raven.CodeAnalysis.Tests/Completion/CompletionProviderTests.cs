using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class CompletionProviderTests
{
    [Theory]
    [InlineData("class Host { func Run() { se~wrong } }", "self", "sewrong")]
    [InlineData("func Run() { goto fi~wrong\nfinish: return }", "finish", "fiwrong")]
    [InlineData("func Run(flag: bool) { if flag { goto fi~ }\nfinish: return }", "finish", "fi")]
    [InlineData("func Run() { goto do~\ndone: return }", "done", "do")]
    [InlineData("func Run() { let text = \"abc\"\n text.Le~ }", "Length", "Le")]
    [InlineData("func Run() { let text = \"abc\"\n te~ }", "text", "te")]
    [InlineData("alias A = System.Math.Ab~wrong", "Abs", "Abwrong")]
    [InlineData("import System.Math.P~", "PI", "P")]
    [InlineData("let day: System.DayOfWeek = .Fr~", "Friday", "Fr")]
    [InlineData("class Host { val Count: int = 0\n func Run() { self.Co~ } }", "Count", "Co")]
    [InlineData("func Wrap(i: int) -> int => i\n1 |> Wr~", "Wrap", "Wr")]
    public void DispatchesToContextAndReplacesTheName(string marked, string expected, string replaced)
    {
        var item = Assert.Single(Complete(marked), item => item.DisplayText == expected);
        var source = marked.Replace("~", "");
        Assert.Equal(replaced, source.Substring(item.ReplacementSpan.Start, item.ReplacementSpan.Length));
    }

    [Fact]
    public void GotoSkipsNestedFunctions()
    {
        var items = Complete("""
            func Run() {
                func Nested() {
                    hidden: return
                }
                finish: goto ~
            }
            """);
        Assert.Contains(items, item => item.DisplayText == "finish");
        Assert.DoesNotContain(items, item => item.DisplayText == "hidden");
    }

    [Theory]
    [InlineData("class Host { static func Run() { se~ } }")]
    [InlineData("func Run() { se~ }")]
    public void StaticContextsDoNotOfferSelf(string marked)
        => Assert.DoesNotContain(Complete(marked), item => item.DisplayText == "self");

    [Theory]
    [InlineData("// te~xt")]
    [InlineData("let text = \"te~xt\"")]
    public void NonCodeHasNoSuggestions(string marked)
        => Assert.Empty(Complete(marked));

    [Fact]
    public void EscapedLabelKeepsItsEscape()
    {
        var item = Assert.Single(Complete("func Run() { @if: goto ~ }"));
        Assert.Equal("@if", item.InsertionText);
        Assert.Equal(0, item.ReplacementSpan.Length);
    }

    [Fact]
    public void AttributeUsesShortName()
        => Assert.Contains(Complete("[System.Obso~]\nclass Host { }"), item => item.DisplayText == "Obsolete");

    [Fact]
    public void FragmentPreservesLocalAndParameterKinds()
    {
        var tree = SyntaxTree.ParseText("func Run() {}");
        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var text = compilation.GetTypeByMetadataName("System.String")!;
        var fragment = SyntaxTree.ParseText("frag");
        var token = fragment.GetRoot().FindToken(3);
        var items = CompletionProvider.GetCompletionsForMacroFragment(token, model, tree.GetRoot(),
            [new MacroFragmentLocal("fragLocal", text, null, null),
             new MacroFragmentLocal("fragParameter", text, null, null, true)], 4).ToList();

        Assert.IsAssignableFrom<LocalSymbol>(Assert.Single(items, item => item.DisplayText == "fragLocal").Symbol);
        Assert.IsAssignableFrom<ParameterSymbol>(Assert.Single(items, item => item.DisplayText == "fragParameter").Symbol);
    }

    private static List<CompletionItem> Complete(string marked)
    {
        var tree = SyntaxTree.ParseText(marked.Replace("~", ""));
        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.ConsoleApplication));
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var caret = CompletionSite.Create(tree, marked.IndexOf('~'));
        return CompletionProvider.GetCompletions(caret.Token, model, caret.Position, caret.ForceInsertionAtCaret).ToList();
    }
}
