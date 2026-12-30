using System.Text;
using System.Xml.Linq;
using System.Text.RegularExpressions;

namespace Raven.CodeAnalysis.Documentation;

public static class DocumentationDisplayFormatter
{
    public static string? FormatForMarkdown(DocumentationComment? documentation, bool linkXrefs = false)
    {
        if (documentation is not DocumentationComment comment || string.IsNullOrWhiteSpace(comment.Content))
            return null;

        return comment.Format switch
        {
            DocumentationFormat.Markdown => FormatMarkdownForDisplay(comment, linkXrefs),
            DocumentationFormat.Xml => FormatXmlForMarkdown(comment.Content),
            _ => comment.Content.Trim()
        };
    }

    private static string FormatMarkdownForDisplay(DocumentationComment documentation, bool linkXrefs)
    {
        var structure = DocumentationStructureExtractor.Extract(documentation);
        var sections = new List<string>();
        if (!string.IsNullOrWhiteSpace(structure.Summary))
            sections.Add(RewriteXrefsForDisplay(structure.Summary.Trim(), linkXrefs));

        if (!string.IsNullOrWhiteSpace(structure.AdditionalBody))
            sections.Add(RewriteXrefsForDisplay(structure.AdditionalBody.Trim(), linkXrefs));

        AppendEntrySection(sections, "Type Parameters", structure.TypeParameters, includeName: true, linkXrefs);
        AppendEntrySection(sections, "Parameters", structure.Parameters, includeName: true, linkXrefs);
        AppendSingleSection(sections, "Returns", structure.Returns, linkXrefs);
        AppendSingleSection(sections, "Value", structure.Value, linkXrefs);
        AppendSingleSection(sections, "Remarks", structure.Remarks, linkXrefs);
        AppendSingleSection(sections, "Example", structure.Example, linkXrefs);
        AppendEntrySection(sections, "Exceptions", structure.Exceptions, includeName: true, linkXrefs);
        AppendEntrySection(sections, "See Also", structure.See.Concat(structure.SeeAlso), includeName: true, linkXrefs);
        AppendSingleSection(sections, "Inherited Documentation", structure.InheritDocReference is null ? null : $"xref:{structure.InheritDocReference}", linkXrefs);

        return string.Join("\n\n", sections.Where(static s => !string.IsNullOrWhiteSpace(s)));
    }

    private static string FormatXmlForMarkdown(string content)
    {
        if (!TryRenderXmlDocumentation(content, out var rendered))
            return $"```xml\n{content.Trim()}\n```";

        return rendered;
    }

    private static bool TryRenderXmlDocumentation(string content, out string rendered)
    {
        rendered = string.Empty;

        try
        {
            var document = XDocument.Parse($"<doc>{content}</doc>", LoadOptions.PreserveWhitespace);
            if (document.Root is not XElement root)
                return false;

            var sections = new List<string>();

            var summary = GetFirstElementBody(root, "summary");
            if (summary is string summaryText && !string.IsNullOrWhiteSpace(summaryText))
                sections.Add(summaryText);

            AppendNamedSection(root, "remarks", "Remarks", sections);
            AppendNamedSection(root, "returns", "Returns", sections);
            AppendNamedSection(root, "value", "Value", sections);
            AppendNamedSection(root, "example", "Example", sections);

            var typeParameters = root.Elements(XName.Get("typeparam"))
                .Select(static element =>
                {
                    var name = (string?)element.Attribute(XName.Get("name"));
                    var body = RenderBlockContent(element);
                    return string.IsNullOrWhiteSpace(name) || string.IsNullOrWhiteSpace(body)
                        ? null
                        : $"- `{name}`: {body}";
                })
                .Where(static entry => !string.IsNullOrWhiteSpace(entry))
                .Cast<string>()
                .ToList();

            if (typeParameters.Count > 0)
                sections.Add($"**Type Parameters**\n\n{string.Join("\n", typeParameters)}");

            var parameters = root.Elements(XName.Get("param"))
                .Select(static element =>
                {
                    var name = (string?)element.Attribute(XName.Get("name"));
                    var body = RenderBlockContent(element);
                    return string.IsNullOrWhiteSpace(name) || string.IsNullOrWhiteSpace(body)
                        ? null
                        : $"- `{name}`: {body}";
                })
                .Where(static entry => !string.IsNullOrWhiteSpace(entry))
                .Cast<string>()
                .ToList();

            if (parameters.Count > 0)
                sections.Add($"**Parameters**\n\n{string.Join("\n", parameters)}");

            var exceptions = root.Elements(XName.Get("exception"))
                .Select(static element =>
                {
                    var cref = RenderCref((string?)element.Attribute(XName.Get("cref")));
                    var body = RenderBlockContent(element);
                    if (string.IsNullOrWhiteSpace(cref) && string.IsNullOrWhiteSpace(body))
                        return null;

                    return string.IsNullOrWhiteSpace(body)
                        ? $"- {cref}"
                        : $"- {cref}: {body}";
                })
                .Where(static entry => !string.IsNullOrWhiteSpace(entry))
                .Cast<string>()
                .ToList();

            if (exceptions.Count > 0)
                sections.Add($"**Exceptions**\n\n{string.Join("\n", exceptions)}");

            if (sections.Count == 0)
                return false;

            rendered = string.Join("\n\n", sections);
            return true;
        }
        catch
        {
            return false;
        }
    }

    private static void AppendNamedSection(XElement root, string elementName, string heading, List<string> sections)
    {
        var body = GetFirstElementBody(root, elementName);
        if (!string.IsNullOrWhiteSpace(body))
            sections.Add($"**{heading}**\n\n{body}");
    }

    private static string? GetFirstElementBody(XElement root, string elementName)
    {
        if (root.Element(XName.Get(elementName)) is not XElement element)
            return null;

        var body = RenderBlockContent(element);
        return string.IsNullOrWhiteSpace(body) ? null : body;
    }

    private static string RenderBlockContent(XElement element)
    {
        var paragraphs = new List<string>();
        var inlineBuffer = new StringBuilder();

        void FlushInline()
        {
            var inline = NormalizeWhitespace(inlineBuffer.ToString());
            if (!string.IsNullOrWhiteSpace(inline))
                paragraphs.Add(inline);

            inlineBuffer.Clear();
        }

        foreach (var node in element.Nodes())
        {
            if (node is XElement child && child.Name.LocalName == "para")
            {
                FlushInline();
                var paragraph = RenderBlockContent(child);
                if (!string.IsNullOrWhiteSpace(paragraph))
                    paragraphs.Add(paragraph);
                continue;
            }

            inlineBuffer.Append(RenderInlineNode(node));
        }

        FlushInline();
        return string.Join("\n\n", paragraphs);
    }

    private static string RenderInlineNode(XNode node)
    {
        return node switch
        {
            XText text => text.Value,
            XElement element => RenderInlineElement(element),
            _ => string.Empty
        };
    }

    private static string RenderInlineElement(XElement element)
    {
        var body = string.Concat(element.Nodes().Select(RenderInlineNode));

        return element.Name.LocalName switch
        {
            "c" => $"`{NormalizeWhitespace(body)}`",
            "code" => $"\n```text\n{body.Trim()}\n```\n",
            "see" => RenderSeeElement(element),
            "seealso" => RenderSeeElement(element),
            "paramref" => $"`{(string?)element.Attribute(XName.Get("name")) ?? NormalizeWhitespace(body)}`",
            "typeparamref" => $"`{(string?)element.Attribute(XName.Get("name")) ?? NormalizeWhitespace(body)}`",
            "br" => "\n",
            _ => body
        };
    }

    private static string RenderSeeElement(XElement element)
    {
        var cref = (string?)element.Attribute(XName.Get("cref"));
        if (!string.IsNullOrWhiteSpace(cref))
            return RenderCref(cref);

        var href = (string?)element.Attribute(XName.Get("href"));
        var body = NormalizeWhitespace(string.Concat(element.Nodes().Select(RenderInlineNode)));
        if (href is string target && !string.IsNullOrWhiteSpace(target))
            return string.IsNullOrWhiteSpace(body) ? target : $"[{body}]({target})";

        return body;
    }

    private static string RenderCref(string? cref)
    {
        if (cref is not string reference || string.IsNullOrWhiteSpace(reference))
            return string.Empty;

        var value = reference.Trim();
        var colon = value.IndexOf(':');
        if (colon >= 0 && colon < value.Length - 1)
            value = value[(colon + 1)..];

        return $"`{value}`";
    }

    private static string NormalizeWhitespace(string text)
    {
        return System.Text.RegularExpressions.Regex.Replace(text, "\\s+", " ").Trim();
    }

    private static void AppendSingleSection(List<string> sections, string heading, string? content, bool linkXrefs)
    {
        if (content is not string value || string.IsNullOrWhiteSpace(value))
            return;

        sections.Add($"**{heading}**\n\n{RewriteXrefsForDisplay(value.Trim(), linkXrefs)}");
    }

    private static void AppendEntrySection(List<string> sections, string heading, IEnumerable<DocumentationEntry> entries, bool includeName, bool linkXrefs)
    {
        var lines = entries
            .Select(entry =>
            {
                var label = includeName && !string.IsNullOrWhiteSpace(entry.Name)
                    ? FormatTagArgument(
                        entry.Reference is null ? entry.Name! : $"xref:{entry.Reference}",
                        linkXrefs,
                        preserveLabel: entry.Reference is null ? entry.Name : null)
                    : null;

                if (string.IsNullOrWhiteSpace(entry.Content))
                    return label is null ? null : $"- {label}";

                var content = RewriteXrefsForDisplay(entry.Content.Trim(), linkXrefs);
                return label is null
                    ? $"- {content}"
                    : $"- {label}: {content}";
            })
            .Where(static entry => !string.IsNullOrWhiteSpace(entry))
            .Cast<string>()
            .ToList();

        if (lines.Count == 0)
            return;

        sections.Add($"**{heading}**\n\n{string.Join("\n", lines)}");
    }

    private static string FormatTagArgument(string argument, bool linkXrefs, string? preserveLabel = null)
    {
        if (argument.StartsWith("xref:", StringComparison.OrdinalIgnoreCase))
            return FormatXrefTarget(argument["xref:".Length..], linkXrefs, preserveLabel);

        return $"`{argument}`";
    }

    private static string RewriteXrefsForDisplay(string markdown, bool linkXrefs)
    {
        if (string.IsNullOrWhiteSpace(markdown))
            return markdown;

        var rewrittenLinks = Regex.Replace(
            markdown,
            @"\[(?<label>[^\]]+)\]\(xref:(?<target>[^)]+)\)",
            match =>
            {
                var label = match.Groups["label"].Value;
                var target = match.Groups["target"].Value;
                return linkXrefs
                    ? $"[{label}]({CreateDocumentationUri(target, label)})"
                    : $"`{label}`";
            });

        return Regex.Replace(
            rewrittenLinks,
            @"(?<!\()xref:(?<target>[A-Z]:[^\s)]+)",
            match => FormatXrefTarget(match.Groups["target"].Value, linkXrefs));
    }

    private static string FormatXrefTarget(string target, bool linkXrefs, string? preserveLabel = null)
    {
        var value = target.Trim();
        var colon = value.IndexOf(':');
        if (colon >= 0 && colon < value.Length - 1)
            value = value[(colon + 1)..];

        if (preserveLabel is string label && !string.IsNullOrWhiteSpace(label))
            value = label;

        return linkXrefs
            ? $"[{value}]({CreateDocumentationUri(target.Trim(), value)})"
            : $"`{value}`";
    }

    private static string CreateDocumentationUri(string target, string label)
    {
        var encodedTarget = Uri.EscapeDataString(target);
        var encodedLabel = Uri.EscapeDataString(label);
        return $"raven-doc:///xref.md?target={encodedTarget}&label={encodedLabel}";
    }
}
