using System.Text;
using System.Xml.Linq;

namespace Raven.CodeAnalysis.Symbols;

internal static class XmlDocumentationMarkdownFormatter
{
    public static string GetXmlContent(XElement member)
    {
        return string.Join(
            Environment.NewLine,
            member.Nodes().Select(static node => node.ToString(SaveOptions.DisableFormatting))).Trim();
    }

    public static string Format(XElement member)
    {
        var sections = new List<string>();

        AddIfNotEmpty(sections, RenderElementBody(member.Element(XName.Get("summary"))));

        var typeParameters = member.Elements(XName.Get("typeparam"))
            .Select(param => (Name: param.Attribute(XName.Get("name"))?.Value, Text: RenderElementBody(param)))
            .Where(static item => !string.IsNullOrWhiteSpace(item.Name) && !string.IsNullOrWhiteSpace(item.Text))
            .Select(static item => $"- `{item.Name}`: {item.Text}")
            .ToArray();
        if (typeParameters.Length > 0)
            sections.Add("**Type Parameters**\n" + string.Join('\n', typeParameters));

        var parameters = member.Elements(XName.Get("param"))
            .Select(param => (Name: param.Attribute(XName.Get("name"))?.Value, Text: RenderElementBody(param)))
            .Where(static item => !string.IsNullOrWhiteSpace(item.Name) && !string.IsNullOrWhiteSpace(item.Text))
            .Select(static item => $"- `{item.Name}`: {item.Text}")
            .ToArray();
        if (parameters.Length > 0)
            sections.Add("**Parameters**\n" + string.Join('\n', parameters));

        AddIfNotEmpty(sections, Prefix("**Returns**", RenderElementBody(member.Element(XName.Get("returns")))));
        AddIfNotEmpty(sections, Prefix("**Value**", RenderElementBody(member.Element(XName.Get("value")))));
        AddIfNotEmpty(sections, Prefix("**Remarks**", RenderElementBody(member.Element(XName.Get("remarks")))));
        AddIfNotEmpty(sections, Prefix("**Example**", RenderElementBody(member.Element(XName.Get("example")))));

        var exceptions = member.Elements(XName.Get("exception"))
            .Select(ex =>
            {
                var cref = NormalizeCref(ex.Attribute(XName.Get("cref"))?.Value);
                var text = RenderElementBody(ex);
                return (cref, text);
            })
            .Where(static item => !string.IsNullOrWhiteSpace(item.cref) || !string.IsNullOrWhiteSpace(item.text))
            .Select(static item =>
                string.IsNullOrWhiteSpace(item.cref)
                    ? $"- {item.text}"
                    : $"- `{item.cref}`: {item.text}")
            .ToArray();
        if (exceptions.Length > 0)
            sections.Add("**Exceptions**\n" + string.Join('\n', exceptions));

        if (sections.Count > 0)
            return string.Join("\n\n", sections);

        // Fallback for unexpected XML payloads.
        return NormalizeWhitespace(RenderNodes(member.Nodes()));
    }

    private static string Prefix(string label, string value)
    {
        if (string.IsNullOrWhiteSpace(value))
            return string.Empty;

        return $"{label}\n{value}";
    }

    private static void AddIfNotEmpty(List<string> sections, string value)
    {
        if (!string.IsNullOrWhiteSpace(value))
            sections.Add(value);
    }

    internal static string RenderElementBody(XElement? element)
    {
        if (element is not XElement value)
            return string.Empty;

        return NormalizeWhitespace(RenderNodes(value.Nodes()));
    }

    private static string RenderNodes(IEnumerable<XNode> nodes)
    {
        var builder = new StringBuilder();
        foreach (var node in nodes)
            RenderNode(node, builder);

        return builder.ToString();
    }

    private static void RenderNode(XNode node, StringBuilder builder)
    {
        switch (node)
        {
            case XText text:
                builder.Append(text.Value);
                break;
            case XElement element:
                RenderElement(element, builder);
                break;
        }
    }

    private static void RenderElement(XElement element, StringBuilder builder)
    {
        switch (element.Name.LocalName)
        {
            case "see":
                var cref = NormalizeCref(element.Attribute(XName.Get("cref"))?.Value);
                if (!string.IsNullOrWhiteSpace(cref))
                    builder.Append('`').Append(cref).Append('`');
                else if (element.Attribute(XName.Get("langword"))?.Value is { Length: > 0 } langword)
                    builder.Append('`').Append(langword).Append('`');
                break;
            case "paramref":
            case "typeparamref":
                if (element.Attribute(XName.Get("name"))?.Value is { Length: > 0 } name)
                    builder.Append('`').Append(name).Append('`');
                break;
            case "c":
                builder.Append('`').Append(NormalizeWhitespace(RenderNodes(element.Nodes()))).Append('`');
                break;
            case "code":
                var code = element.Value.Trim();
                if (code.Length > 0)
                    builder.Append("\n```text\n").Append(code).Append("\n```\n");
                break;
            case "para":
                builder.Append('\n').Append('\n');
                builder.Append(NormalizeWhitespace(RenderNodes(element.Nodes())));
                builder.Append('\n').Append('\n');
                break;
            case "br":
                builder.Append('\n');
                break;
            default:
                foreach (var child in element.Nodes())
                    RenderNode(child, builder);
                break;
        }
    }

    private static string NormalizeCref(string? cref)
    {
        if (cref is not string value)
            return string.Empty;
        if (string.IsNullOrWhiteSpace(value))
            return string.Empty;

        var normalized = value.Length > 2 && value[1] == ':' ? value.Substring(2) : value;
        return normalized.Replace("#ctor", "ctor", StringComparison.Ordinal);
    }

    private static string NormalizeWhitespace(string text)
    {
        if (string.IsNullOrWhiteSpace(text))
            return string.Empty;

        var normalizedNewlines = text.Replace("\r\n", "\n", StringComparison.Ordinal);
        var lines = normalizedNewlines.Split('\n')
            .Select(static line => line.Trim())
            .ToArray();

        // Collapse consecutive blank lines.
        var result = new List<string>(lines.Length);
        var lastBlank = false;
        foreach (var line in lines)
        {
            var isBlank = line.Length == 0;
            if (isBlank && lastBlank)
                continue;

            result.Add(line);
            lastBlank = isBlank;
        }

        return string.Join('\n', result).Trim();
    }
}
