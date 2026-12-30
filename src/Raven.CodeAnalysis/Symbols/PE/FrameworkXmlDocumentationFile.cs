using System.Diagnostics.CodeAnalysis;
using System.Xml.Linq;

namespace Raven.CodeAnalysis.Symbols;

internal sealed class FrameworkXmlDocumentationFile
{
    private readonly Dictionary<string, XElement> _members;

    private FrameworkXmlDocumentationFile(Dictionary<string, XElement> members)
    {
        _members = members;
    }

    public static FrameworkXmlDocumentationFile? TryLoad(string assemblyPath)
    {
        if (Path.ChangeExtension(assemblyPath, ".xml") is not string xmlPath)
            return null;
        if (string.IsNullOrWhiteSpace(xmlPath) || !File.Exists(xmlPath))
            return null;

        try
        {
            var document = XDocument.Load(xmlPath, LoadOptions.PreserveWhitespace);
            var members = document.Root?
                .Element(XName.Get("members"))?
                .Elements(XName.Get("member"))
                .Select(member => (Name: member.Attribute(XName.Get("name"))?.Value, Element: member))
                .Where(static item => !string.IsNullOrWhiteSpace(item.Name))
                .ToDictionary(static item => item.Name!, static item => item.Element, StringComparer.Ordinal);

            if (members is not Dictionary<string, XElement> loaded || loaded.Count == 0)
                return null;

            return new FrameworkXmlDocumentationFile(loaded);
        }
        catch
        {
            return null;
        }
    }

    public bool TryGetMember(string memberId, [NotNullWhen(true)] out XElement? member)
        => _members.TryGetValue(memberId, out member);
}

