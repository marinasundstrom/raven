using System.Collections.Immutable;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class RavenDocumentationContractTests
{
    [Fact]
    public void RavenDocumentationLoader_NormalizesMarkdownAndXmlIntoTheSameRoles()
    {
        var markdown = DocumentationComment.Create(
            DocumentationFormat.Markdown,
            """
Parses a widget.

@parameter text Input text.
@result The parsed widget.
@throws T:System.FormatException Invalid input.
""");
        var xml = DocumentationComment.Create(
            DocumentationFormat.Xml,
            """
<summary>Parses a widget.</summary>
<param name="text">Input text.</param>
<returns>The parsed widget.</returns>
<exception cref="T:System.FormatException">Invalid input.</exception>
""");

        var markdownDocumentation = RavenDocumentationLoader.Load(markdown);
        var xmlDocumentation = RavenDocumentationLoader.Load(xml);

        Assert.Equal("Parses a widget.", markdownDocumentation.GetSection(DocumentationSectionKind.Summary));
        Assert.Equal(
            markdownDocumentation.GetSection(DocumentationSectionKind.Result),
            xmlDocumentation.GetSection(DocumentationSectionKind.Result));

        var markdownParameter = Assert.Single(markdownDocumentation.GetAssociations(DocumentationAssociationKind.Parameter));
        var xmlParameter = Assert.Single(xmlDocumentation.GetAssociations(DocumentationAssociationKind.Parameter));
        Assert.Equal(markdownParameter, xmlParameter);

        var markdownError = Assert.Single(markdownDocumentation.GetAssociations(DocumentationAssociationKind.Error));
        var xmlError = Assert.Single(xmlDocumentation.GetAssociations(DocumentationAssociationKind.Error));
        Assert.Equal(markdownError, xmlError);
    }
    [Fact]
    public void IndependentlyLoadedModelsHaveValueEquality()
    {
        var comment = DocumentationComment.Create(DocumentationFormat.Markdown, "Summary.\n\n@param item Input.");
        var first = RavenDocumentationLoader.Load(comment);
        var second = RavenDocumentationLoader.Load(comment);
        Assert.NotSame(first, second);
        Assert.True(first.Equals((object)second));
        Assert.True(first == second);
        Assert.False(first != second);
        Assert.Equal(first.GetHashCode(), second.GetHashCode());
        Assert.True(Assert.IsAssignableFrom<IEquatable<RavenDocumentation>>(first).Equals(second));
        Assert.False(first.Equals((object?)null));
        Assert.False(first.Equals("other"));
        Assert.False(first == null);
        Assert.False(null == first);
        Assert.True(first != null);
        RavenDocumentation? absent = null;
        Assert.True(absent == null);
        Assert.Empty(typeof(RavenDocumentation).GetConstructors());
    }

    [Theory]
    [InlineData("format")]
    [InlineData("source")]
    [InlineData("sections")]
    [InlineData("associations")]
    [InlineData("inheritance")]
    public void EqualityIncludesProvenanceAndOrderedContent(string changed)
    {
        var sections = ImmutableArray.Create(new DocumentationSection(DocumentationSectionKind.Summary, "First"),
            new DocumentationSection(DocumentationSectionKind.Remarks, "Second"));
        var associations = ImmutableArray.Create(new DocumentationAssociation(DocumentationAssociationKind.Parameter, "a", null, "A"),
            new DocumentationAssociation(DocumentationAssociationKind.Parameter, "b", null, "B"));
        var first = new RavenDocumentation(DocumentationFormat.Markdown, "source", sections, associations, null);
        var second = new RavenDocumentation(changed == "format" ? DocumentationFormat.Xml : DocumentationFormat.Markdown,
            changed == "source" ? "other" : "source",
            changed == "sections" ? sections.Reverse().ToImmutableArray() : sections,
            changed == "associations" ? associations.Reverse().ToImmutableArray() : associations,
            changed == "inheritance" ? "T:Base" : null);
        Assert.False(first.Equals(second));
        Assert.True(first != second);
    }

    [Fact]
    public void LookupPreservesFirstSectionAndAssociationOrder()
    {
        var first = new DocumentationAssociation(DocumentationAssociationKind.Parameter, "a", null, "A");
        var last = first with { Name = "b", Content = "B" };
        var model = new RavenDocumentation(DocumentationFormat.Markdown, "source",
            [new(DocumentationSectionKind.Summary, "First"), new(DocumentationSectionKind.Summary, "Second")],
            [first, new(DocumentationAssociationKind.Error, null, "T:Failure", "Fails"), last], null);
        Assert.Equal("First", model.GetSection(DocumentationSectionKind.Summary));
        Assert.Null(model.GetSection(DocumentationSectionKind.Example));
        Assert.Equal(new[] { first, last }, model.GetAssociations(DocumentationAssociationKind.Parameter));
        Assert.Empty(model.GetAssociations(DocumentationAssociationKind.RelatedLink));
        var (kind, name, reference, content) = first;
        Assert.Equal(DocumentationAssociationKind.Parameter, kind);
        Assert.Equal("a", name);
        Assert.Null(reference);
        Assert.Equal("A", content);
    }

    [Fact]
    public void NullInputProducesEqualEmptyModels()
    {
        var first = RavenDocumentationLoader.Load(null);
        var second = RavenDocumentationLoader.Load(null);
        Assert.True(first.Equals(second));
        Assert.Equal(DocumentationFormat.Markdown, first.SourceFormat);
        Assert.Equal(string.Empty, first.SourceText);
        Assert.Empty(first.Sections);
        Assert.Empty(first.Associations);
        Assert.Null(first.InheritedFrom);
        Assert.Null(first.GetSection(DocumentationSectionKind.Summary));
    }
}
