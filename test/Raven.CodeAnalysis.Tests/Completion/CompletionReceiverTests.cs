using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class CompletionReceiverTests
{
    [Theory]
    [InlineData("func Run() { let text = \"abc\"\n text.Le| }", "Length")]
    [InlineData("func Run(text: string?) { text!.Le| }", "Length")]
    [InlineData("func Run(value: object) { if value is string text { text.Le| } }", "Length")]
    [InlineData("func Run(items: string[]) { for text in items { text.Le| } }", "Length")]
    [InlineData("func Run() { nameof(Run).Le| }", "Length")]
    [InlineData("func Make() -> string { return \"abc\" }\nfunc Run() { Make().Le| }", "Length")]
    [InlineData("import System.*\nfunc Create() -> IDisposable { return default!.Di| }", "Dispose")]
    public void ResolvesMemberReceiver(string marked, string expected)
    {
        var items = GetItems(marked);
        Assert.Contains(items, item => item.DisplayText == expected);
    }

    [Theory]
    [InlineData("func Run(flag: bool) { if flag { let hidden = \"text\" }\n hidden.Le| }")]
    [InlineData("func Run() { hidden.Le|\n let hidden = \"text\" }")]
    public void DoesNotSuggestMembersOfInvisibleLocals(string marked)
    {
        Assert.DoesNotContain(GetItems(marked), item => item.DisplayText == "Length");
    }

    private static List<CompletionItem> GetItems(string marked)
    {
        var tree = SyntaxTree.ParseText(marked.Replace("|", ""));
        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var caret = CompletionSite.Create(tree, marked.IndexOf('|'));
        var site = MemberAccessCompletion.Create(caret.Token, caret.Position, caret.ForceInsertionAtCaret);
        Assert.True(site.HasValue);
        var context = caret.Token.Parent!;
        var binder = model.GetBinder(context);
        model.EnsurePrecedingGlobalStatementsBoundForSemanticQuery(context);
        var lookup = new CompletionReceiver(model, binder, context, [], false);
        var receiver = lookup.Resolve(site.Value.Receiver);
        var items = new List<CompletionItem>();
        site.Value.AddItems(model, binder, caret.Token, receiver.Symbol, receiver.Type, null, false,
            new HashSet<string>(), items);
        return items;
    }
}
