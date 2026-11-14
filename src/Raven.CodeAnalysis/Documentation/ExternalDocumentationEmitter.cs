using System.Security;
using System.Text;
using System.Text.Json;
using System.Xml.Linq;

namespace Raven.CodeAnalysis.Documentation;

internal static partial class ExternalDocumentationEmitter
{
    private const string InvariantLocale = "invariant";
    private const string SymbolsPath = "symbols";

    public static string WriteMarkdownDocumentation(string assemblyName, string outputPath, IEnumerable<DocumentationEmissionEntry> entries)
    {
        var docsRoot = NormalizeMarkdownOutputPath(outputPath);

        if (Directory.Exists(docsRoot))
            Directory.Delete(docsRoot, recursive: true);

        Directory.CreateDirectory(docsRoot);
        var symbolsRoot = Path.Combine(docsRoot, InvariantLocale, SymbolsPath);
        Directory.CreateDirectory(symbolsRoot);

        foreach (var entry in entries)
        {
            var memberDirectory = Path.Combine(symbolsRoot, entry.MemberId[0].ToString());
            Directory.CreateDirectory(memberDirectory);
            var filePath = Path.Combine(memberDirectory, DocumentationCommentIdBuilder.GetMarkdownPathHash(entry.MemberId) + ".md");
            var markdown = MarkdownDocumentationFrontMatter.Write(
                entry.Comment.Content,
                ("xref", entry.MemberId));
            File.WriteAllText(filePath, markdown);
        }

        var manifest = new DocumentationManifest(1, assemblyName, "markdown", "doc-comment-id",
            InvariantLocale, SymbolsPath);

        File.WriteAllText(
            Path.Combine(docsRoot, "manifest.json"),
            JsonSerializer.Serialize(manifest, new JsonSerializerOptions { WriteIndented = true, PropertyNamingPolicy = JsonNamingPolicy.CamelCase }));

        return docsRoot;
    }

    public static string WriteXmlDocumentation(string assemblyName, string outputPath, IEnumerable<DocumentationEmissionEntry> entries)
    {
        var xmlPath = NormalizeXmlOutputPath(outputPath);
        var directory = Path.GetDirectoryName(xmlPath);
        if (directory is string directoryPath && directoryPath.Length > 0)
            Directory.CreateDirectory(directoryPath);

        var orderedEntries = entries.OrderBy(static entry => entry.MemberId, StringComparer.Ordinal).ToList();

        var builder = new StringBuilder();
        builder.AppendLine("<?xml version=\"1.0\"?>");
        builder.AppendLine("<doc>");
        builder.AppendLine("  <assembly>");
        builder.Append("    <name>");
        builder.Append(SecurityElement.Escape(assemblyName));
        builder.AppendLine("</name>");
        builder.AppendLine("  </assembly>");
        builder.AppendLine("  <members>");

        foreach (var entry in orderedEntries)
        {
            builder.Append("    <member name=\"");
            builder.Append(SecurityElement.Escape(entry.MemberId));
            builder.AppendLine("\">");
            AppendXmlMemberBody(builder, entry.Comment);
            builder.AppendLine("    </member>");
        }

        builder.AppendLine("  </members>");
        builder.AppendLine("</doc>");
        File.WriteAllText(xmlPath, builder.ToString());

        return xmlPath;
    }

    private static void AppendXmlMemberBody(StringBuilder builder, DocumentationComment comment)
    {
        var body = comment.Content.Trim();
        if (string.IsNullOrWhiteSpace(body))
        {
            builder.AppendLine("      <summary />");
            return;
        }

        if (comment.Format == DocumentationFormat.Xml && TryNormalizeXmlFragment(body, out var fragment) && fragment is string normalizedFragment)
        {
            foreach (var line in normalizedFragment.Split(Environment.NewLine))
            {
                builder.Append("      ");
                builder.AppendLine(line);
            }

            return;
        }

        if (comment.Format == DocumentationFormat.Markdown)
        {
            AppendMarkdownAsXml(builder, comment);
            return;
        }

        builder.Append("      <summary>");
        builder.Append(SecurityElement.Escape(body));
        builder.AppendLine("</summary>");
    }

    private static void AppendMarkdownAsXml(StringBuilder builder, DocumentationComment comment)
    {
        var documentation = RavenDocumentationLoader.Load(comment);

        AppendXmlSection(builder, documentation, DocumentationSectionKind.Summary, "summary");

        foreach (var association in documentation.GetAssociations(DocumentationAssociationKind.TypeParameter))
            AppendXmlElement(builder, "typeparam", MarkdownDocumentationTextConverter.ToPlainText(association.Content), ("name", association.Name));

        foreach (var association in documentation.GetAssociations(DocumentationAssociationKind.Parameter))
            AppendXmlElement(builder, "param", MarkdownDocumentationTextConverter.ToPlainText(association.Content), ("name", association.Name));

        AppendXmlSection(builder, documentation, DocumentationSectionKind.Result, "returns");
        AppendXmlSection(builder, documentation, DocumentationSectionKind.Value, "value");
        var remarks = documentation.GetSection(DocumentationSectionKind.Remarks);
        if (string.IsNullOrWhiteSpace(remarks))
            remarks = documentation.GetSection(DocumentationSectionKind.Details);

        AppendXmlElement(builder, "remarks", MarkdownDocumentationTextConverter.ToPlainText(remarks));
        AppendXmlSection(builder, documentation, DocumentationSectionKind.Example, "example");

        foreach (var association in documentation.GetAssociations(DocumentationAssociationKind.Error))
            AppendXmlElement(builder, "exception", MarkdownDocumentationTextConverter.ToPlainText(association.Content), ("cref", association.Reference));

        foreach (var association in documentation.GetAssociations(DocumentationAssociationKind.Link))
            AppendXmlElement(builder, "see", MarkdownDocumentationTextConverter.ToPlainText(association.Content), ("cref", association.Reference));

        foreach (var association in documentation.GetAssociations(DocumentationAssociationKind.RelatedLink))
            AppendXmlElement(builder, "seealso", MarkdownDocumentationTextConverter.ToPlainText(association.Content), ("cref", association.Reference));

        if (!string.IsNullOrWhiteSpace(documentation.InheritedFrom))
            AppendXmlElement(builder, "inheritdoc", attributes: [("cref", documentation.InheritedFrom)]);
    }

    private static void AppendXmlSection(
        StringBuilder builder,
        RavenDocumentation documentation,
        DocumentationSectionKind sectionKind,
        string elementName)
        => AppendXmlElement(
            builder,
            elementName,
            MarkdownDocumentationTextConverter.ToPlainText(documentation.GetSection(sectionKind)));

    private static void AppendXmlElement(
        StringBuilder builder,
        string elementName,
        string? content = null,
        params (string Name, string? Value)[] attributes)
    {
        var hasAnyAttributes = attributes.Any(static attribute => !string.IsNullOrWhiteSpace(attribute.Name) && !string.IsNullOrWhiteSpace(attribute.Value));
        var normalizedContent = content is string text && !string.IsNullOrWhiteSpace(text) ? text.Trim() : null;

        if (normalizedContent is null && !hasAnyAttributes)
            return;

        builder.Append("      <");
        builder.Append(elementName);

        foreach (var (name, value) in attributes)
        {
            if (string.IsNullOrWhiteSpace(name) || string.IsNullOrWhiteSpace(value))
                continue;

            builder.Append(' ');
            builder.Append(name);
            builder.Append("=\"");
            builder.Append(SecurityElement.Escape(value));
            builder.Append('"');
        }

        if (normalizedContent is null)
        {
            builder.AppendLine(" />");
            return;
        }

        builder.Append('>');
        builder.Append(SecurityElement.Escape(normalizedContent));
        builder.Append("</");
        builder.Append(elementName);
        builder.AppendLine(">");
    }

    private static bool TryNormalizeXmlFragment(string content, out string? fragment)
    {
        fragment = null;

        try
        {
            var wrapper = XElement.Parse("<root>" + content + "</root>");
            fragment = string.Join(
                Environment.NewLine,
                wrapper.Nodes().Select(static node => node.ToString(SaveOptions.DisableFormatting)));
            return true;
        }
        catch
        {
            return false;
        }
    }

    private static string NormalizeMarkdownOutputPath(string outputPath)
    {
        if (string.IsNullOrWhiteSpace(outputPath))
            throw new ArgumentException("Output path is required.", nameof(outputPath));

        if (outputPath.EndsWith(".docs", StringComparison.OrdinalIgnoreCase))
            return outputPath;

        return Path.HasExtension(outputPath)
            ? Path.ChangeExtension(outputPath, ".docs")
            : outputPath;
    }

    private static string NormalizeXmlOutputPath(string outputPath)
    {
        if (string.IsNullOrWhiteSpace(outputPath))
            throw new ArgumentException("Output path is required.", nameof(outputPath));

        return Path.HasExtension(outputPath)
            ? Path.ChangeExtension(outputPath, ".xml")
            : outputPath + ".xml";
    }

}
