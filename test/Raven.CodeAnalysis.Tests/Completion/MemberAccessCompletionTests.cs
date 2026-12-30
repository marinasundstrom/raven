using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class MemberAccessCompletionTests
{
    [Theory]
    [InlineData("item.Le~ngth", "Le", "Length", false)]
    [InlineData("item?.Le~ngth", "Le", "Length", true)]
    [InlineData("item.~", "", "", false)]
    [InlineData("item?.~", "", "", true)]
    [InlineData("item.~Length", "", "", false)]
    public void CaretSelectsPrefixAndReplacement(string marked, string prefix, string replacement, bool conditional)
    {
        var tree = SyntaxTree.ParseText(marked.Replace("~", ""));
        var caret = CompletionSite.Create(tree, marked.IndexOf('~'));
        var site = MemberAccessCompletion.Create(caret.Token, caret.Position, caret.ForceInsertionAtCaret);
        Assert.True(site.HasValue);
        Assert.Equal("item", site.Value.Receiver.ToString());
        Assert.Equal(conditional, site.Value.OrdinaryAccess is null);
        Assert.Equal(prefix, site.Value.Prefix);
        Assert.Equal(new TextSpan(caret.Position - prefix.Length, replacement.Length), site.Value.ReplacementSpan);
    }

    [Theory]
    [InlineData("item.Le", false, "Length")]
    [InlineData("item?.Le", false, "Length")]
    [InlineData("item.Le", true, null)]
    [InlineData("item.Em", true, "Empty")]
    [InlineData("item.Em", false, null)]
    [InlineData("item().ToStr", false, "ToString()")]
    [InlineData("item()?.ToStr", false, "ToString()")]
    public void ReceiverControlsVisibleMembers(string source, bool typeAccess, string? expected)
    {
        var (model, caret, site) = Create(source);
        var text = model.Compilation.GetTypeByMetadataName("System.String")!;
        var items = new List<CompletionItem>();
        site.AddItems(model, model.GetBinder(model.SyntaxTree.GetRoot()), caret.Token,
            typeAccess ? text : null, text, null, false, new HashSet<string>(), items);
        if (expected is null)
        {
            Assert.Empty(items);
            return;
        }

        Assert.Contains(items, item => item.InsertionText == expected && item.ReplacementSpan == site.ReplacementSpan);
        Assert.All(items, item => Assert.Equal(typeAccess, item.Symbol!.IsStatic));
    }

    [Theory]
    [InlineData("run().ToStr", true)]
    [InlineData("run()?.ToStr", true)]
    [InlineData("run().ToStr", false)]
    [InlineData("run()?.ToStr", false)]
    public void VoidInvocationDoesNotOfferObjectMembers(string source, bool knownMethod)
    {
        var (model, caret, site) = Create(source);
        var method = model.Compilation.GetTypeByMetadataName("System.GC")!.GetMembers("Collect").OfType<MethodSymbol>().First();
        var items = new List<CompletionItem>();
        site.AddItems(model, model.GetBinder(model.SyntaxTree.GetRoot()), caret.Token, knownMethod ? method : null,
            knownMethod ? model.Compilation.GetTypeByMetadataName("System.String") : method.ReturnType,
            null, false, new HashSet<string>(), items);
        Assert.Empty(items);
    }

    private static (SemanticModel, CompletionSite, MemberAccessCompletion) Create(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.ConsoleApplication));
        compilation.EnsureSetup();
        var caret = CompletionSite.Create(tree, source.Length);
        var site = MemberAccessCompletion.Create(caret.Token, caret.Position, caret.ForceInsertionAtCaret);
        Assert.True(site.HasValue);
        return (compilation.GetSemanticModel(tree), caret, site.Value);
    }
}
