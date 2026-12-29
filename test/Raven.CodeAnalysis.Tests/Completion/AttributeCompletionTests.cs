using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public class AttributeCompletionTests
{
    [Theory]
    [InlineData("Obs|cure", null, "Obs", "Obscure")]
    [InlineData("System.Obs|cure", "System", "Obs", "Obscure")]
    [InlineData("System.|", "System", "", "")]
    [InlineData("System.ObsoleteAttr|", "System", "ObsoleteAttr", "ObsoleteAttr")]
    public void NameSiteFiltersBeforeCaretAndDeduplicatesMetadataTypes(string marked, string? receiver, string prefix, string replaced)
    {
        var tree = SyntaxTree.ParseText($"[{marked.Replace("|", "")}]\nclass Host {{}}");
        var attribute = tree.GetRoot().DescendantNodes().OfType<AttributeSyntax>().Single();
        var site = AttributeCompletion.Create(attribute, marked.IndexOf('|') + 1, "unused", default)!.Value;
        Assert.Equal(receiver, site.Receiver?.ToString());
        Assert.Equal(prefix, site.Prefix);
        Assert.Equal(replaced, tree.GetText().ToString(site.ReplacementSpan));

        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var obsolete = compilation.GetTypeByMetadataName("System.ObsoleteAttribute")!;
        var text = compilation.GetTypeByMetadataName("System.String")!;
        var items = new List<CompletionItem>();
        site.AddItems([text, obsolete, obsolete], false, new HashSet<string>(), items);
        var item = Assert.Single(items);
        Assert.Same(obsolete, item.Symbol);
        Assert.Equal("Obsolete", item.InsertionText);
        Assert.Equal("Obsolete".Length, item.CursorOffset);
        Assert.Equal(site.ReplacementSpan, item.ReplacementSpan);
    }

    [Fact]
    public void ArgumentListDoesNotOfferAttributeNames()
    {
        var tree = SyntaxTree.ParseText("[Obsolete(1)]\nclass Host {}");
        var attribute = tree.GetRoot().DescendantNodes().OfType<AttributeSyntax>().Single();
        Assert.Null(AttributeCompletion.Create(attribute, attribute.ArgumentList!.Span.Start, "", default));
    }
}
