using System.Xml.Linq;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Symbols;

internal sealed class ExternalDocumentationSet
{
    private readonly MarkdownDocumentationFile? _markdown;
    private readonly FrameworkXmlDocumentationFile? _xml;

    private ExternalDocumentationSet(MarkdownDocumentationFile? markdown, FrameworkXmlDocumentationFile? xml)
    {
        _markdown = markdown;
        _xml = xml;
    }

    public static ExternalDocumentationSet? TryLoad(string assemblyPath)
    {
        var markdown = MarkdownDocumentationFile.TryLoad(assemblyPath);
        var xml = FrameworkXmlDocumentationFile.TryLoad(assemblyPath);

        if (markdown is null && xml is null)
            return null;

        return new ExternalDocumentationSet(markdown, xml);
    }

    public DocumentationComment? GetDocumentationComment(string memberId)
    {
        if (_markdown?.TryGetMember(memberId, out var markdownComment) == true)
            return markdownComment;

        if (_xml is not FrameworkXmlDocumentationFile xml ||
            !xml.TryGetMember(memberId, out var candidate) || candidate is not XElement member)
            return null;

        var xmlContent = XmlDocumentationMarkdownFormatter.GetXmlContent(member);
        if (!string.IsNullOrWhiteSpace(xmlContent))
        {
            return DocumentationComment.Create(
                DocumentationFormat.Xml,
                xmlContent,
                rawText: member.ToString(SaveOptions.DisableFormatting));
        }

        return null;
    }
}

