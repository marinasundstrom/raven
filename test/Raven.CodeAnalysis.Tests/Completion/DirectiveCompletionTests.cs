using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class DirectiveCompletionTests
{
    [Theory]
    [InlineData("alias Area = System.Math.Ab|wrong", "Abs", "Abwrong")]
    [InlineData("alias Area = System.Math.|", "Abs", "")]
    [InlineData("alias Folder = System.Environment.Sp|wrong", "SpecialFolder", "Spwrong")]
    [InlineData("alias Root = Sys|wrong", "System", "Syswrong")]
    [InlineData("alias Root = |", "System", "")]
    [InlineData("import Sys|wrong", "System", "Syswrong")]
    [InlineData("import System.Math.P|wrong", "PI", "Pwrong")]
    [InlineData("import\tSystem.Environment.Sp|wrong", "SpecialFolder", "Spwrong")]
    public void ReplacesWholeNameUsingPrefixAtCaret(string marked, string expected, string replacement)
    {
        var items = Complete(marked);
        var item = Assert.Single(items, candidate => candidate.DisplayText == expected);
        var start = replacement.Length == 0 ? marked.IndexOf('|')
            : marked.Replace("|", "").LastIndexOf(replacement, System.StringComparison.Ordinal);
        Assert.Equal(new TextSpan(start, replacement.Length), item.ReplacementSpan);
        Assert.DoesNotContain(items, candidate => candidate.DisplayText == "*");
    }

    [Fact]
    public void ImportIncludesWildcardAndConstantsButNotMethods()
    {
        var items = Complete("import System.Math.|");
        Assert.Equal("*", items[0].DisplayText);
        Assert.Contains(items, item => item.DisplayText == "PI");
        Assert.DoesNotContain(items, item => item.DisplayText == "Abs");
    }

    [Theory]
    [InlineData("alias X = Unknown.Name.|")]
    [InlineData("import Unknown.Name.|")]
    public void MissingReceiverDoesNotFallBackToGlobals(string marked)
        => Assert.Empty(Complete(marked));

    [Fact]
    public void QualifiedTypeAnnotationPreservesReplacementAndCursor()
    {
        const string marked = "let value: System.Environment.Sp|wrong";
        var item = Assert.Single(Complete(marked, qualified: true), candidate => candidate.DisplayText == "SpecialFolder");
        Assert.Equal(new TextSpan(marked.IndexOf('|') - 2, "Spwrong".Length), item.ReplacementSpan);
        Assert.Equal(item.InsertionText.Length, item.CursorOffset);
    }

    private static List<CompletionItem> Complete(string marked, bool qualified = false)
    {
        var tree = SyntaxTree.ParseText(marked.Replace("|", ""));
        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var caret = CompletionSite.Create(tree, marked.IndexOf('|'));
        var token = caret.Token;
        var context = token.Parent!;
        var receiver = new CompletionReceiver(model, model.GetBinder(context), context, [], false);
        var directives = new DirectiveCompletion(new CompletionNameLookup(receiver), false);
        var items = new List<CompletionItem>();
        var seen = new HashSet<string>();
        var handled = directives.TryAdd(token, caret.Position, CompletionText.GetPrefix(token, caret.Position),
            token.Span, seen, items);
        Assert.Equal(!qualified, handled);
        if (qualified)
        {
            var name = token.GetAncestor<QualifiedNameSyntax>()!;
            directives.AddQualified(name, ((SimpleNameSyntax)name.Right).Identifier, caret.Position, seen, items);
        }
        return items;
    }
}
