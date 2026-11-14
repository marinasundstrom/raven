using System.Collections.Concurrent;
using System.Collections.Immutable;
using System.Reflection;
using System.Text.Json;
using System.Xml.Linq;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Symbols;

internal static class ExternalDocumentationProvider
{
    private static readonly ConcurrentDictionary<string, CachedExternalDocumentationSet> s_files =
        new(StringComparer.OrdinalIgnoreCase);

    public static DocumentationComment? GetDocumentationComment(PESymbol symbol)
    {
        if (!TryGetMemberId(symbol, out var memberId))
            return null;

        if (!TryGetAssemblyLocation(symbol, out var assemblyLocation))
            return null;

        var fingerprint = ExternalDocumentationFingerprint.Create(assemblyLocation);
        var cached = s_files.AddOrUpdate(
            assemblyLocation,
            static (path, currentFingerprint) => CachedExternalDocumentationSet.Load(path, currentFingerprint),
            static (path, existing, currentFingerprint) => existing.Fingerprint == currentFingerprint
                ? existing
                : CachedExternalDocumentationSet.Load(path, currentFingerprint),
            fingerprint);
        var docs = cached.Documentation;

        if (docs is null)
            return null;

        var documentation = docs.GetDocumentationComment(memberId);
        // Projected union cases have a logical name, but older/externally authored
        // sidecars may use the physical carrier identity from CLI metadata.
        if (documentation is null && symbol is PEUnionCaseSymbol unionCase)
            documentation = docs.GetDocumentationComment(
                DocumentationCommentIdBuilder.GetTypeMemberId(unionCase.GetTypeInfo().AsType()));
        return documentation;
    }

    private readonly record struct CachedExternalDocumentationSet(
        ExternalDocumentationFingerprint Fingerprint,
        ExternalDocumentationSet? Documentation)
    {
        public static CachedExternalDocumentationSet Load(
            string assemblyPath,
            ExternalDocumentationFingerprint fingerprint)
        {
            return new CachedExternalDocumentationSet(
                fingerprint,
                ExternalDocumentationSet.TryLoad(assemblyPath));
        }
    }

    private readonly record struct ExternalDocumentationFingerprint(
        ExternalDocumentationFileStamp Assembly,
        ExternalDocumentationFileStamp MarkdownManifest,
        ExternalDocumentationFileStamp Xml)
    {
        public static ExternalDocumentationFingerprint Create(string assemblyPath)
        {
            var directory = Path.GetDirectoryName(assemblyPath);
            var assemblyName = Path.GetFileNameWithoutExtension(assemblyPath);
            var markdownManifestPath = string.IsNullOrWhiteSpace(directory) || string.IsNullOrWhiteSpace(assemblyName)
                ? string.Empty
                : Path.Combine(directory, $"{assemblyName}.docs", "manifest.json");

            return new ExternalDocumentationFingerprint(
                ExternalDocumentationFileStamp.Create(assemblyPath),
                ExternalDocumentationFileStamp.Create(markdownManifestPath),
                ExternalDocumentationFileStamp.Create(Path.ChangeExtension(assemblyPath, ".xml")));
        }
    }

    private readonly record struct ExternalDocumentationFileStamp(
        bool Exists,
        long Length,
        long LastWriteTimeUtcTicks)
    {
        public static ExternalDocumentationFileStamp Create(string path)
        {
            if (string.IsNullOrWhiteSpace(path))
                return default;

            try
            {
                var file = new FileInfo(path);
                return file.Exists
                    ? new ExternalDocumentationFileStamp(true, file.Length, file.LastWriteTimeUtc.Ticks)
                    : default;
            }
            catch
            {
                return default;
            }
        }
    }

    private static bool TryGetAssemblyLocation(PESymbol symbol, out string assemblyLocation)
    {
        assemblyLocation = string.Empty;

        try
        {
            if (symbol.ContainingAssembly is not PEAssemblySymbol peAssembly)
                return false;

            if (!string.IsNullOrWhiteSpace(peAssembly.AssemblyPath))
            {
                assemblyLocation = peAssembly.AssemblyPath!;
                return true;
            }

            var assembly = peAssembly.GetAssemblyInfo();
            assemblyLocation = assembly.Location;
            return !string.IsNullOrWhiteSpace(assemblyLocation);
        }
        catch
        {
            return false;
        }
    }

    private static bool TryGetMemberId(PESymbol symbol, out string memberId)
    {
        memberId = symbol switch
        {
            PENamespaceSymbol { IsGlobalNamespace: false } ns => "N:" + ns.ToMetadataName(),
            PEUnionCaseSymbol type => DocumentationCommentIdBuilder.GetTypeMemberId(type),
            PENamedTypeSymbol type => DocumentationCommentIdBuilder.GetTypeMemberId(type.GetTypeInfo().AsType()),
            PEMethodSymbol method => DocumentationCommentIdBuilder.GetMethodMemberId(method.ReflectionMethodBase),
            PEPropertySymbol property => DocumentationCommentIdBuilder.GetPropertyMemberId(property.GetPropertyInfo()),
            PEFieldSymbol field => DocumentationCommentIdBuilder.GetFieldMemberId(field.GetFieldInfo()),
            PEEventSymbol @event => DocumentationCommentIdBuilder.GetEventMemberId(@event.GetEventInfo()),
            _ => string.Empty
        };

        return memberId.Length > 0;
    }
}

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

        if (_xml?.TryGetMember(memberId, out var member) == true)
        {
            var xmlContent = XmlDocumentationMarkdownFormatter.GetXmlContent(member);
            if (!string.IsNullOrWhiteSpace(xmlContent))
            {
                return DocumentationComment.Create(
                    DocumentationFormat.Xml,
                    xmlContent,
                    rawText: member.ToString(SaveOptions.DisableFormatting));
            }
        }

        return null;
    }
}

internal sealed class MarkdownDocumentationFile
{
    private readonly ImmutableArray<string> _symbolsRootPaths;
    private readonly ConcurrentDictionary<string, DocumentationComment?> _cache = new(StringComparer.Ordinal);

    private MarkdownDocumentationFile(ImmutableArray<string> symbolsRootPaths)
    {
        _symbolsRootPaths = symbolsRootPaths;
    }

    public static MarkdownDocumentationFile? TryLoad(string assemblyPath)
    {
        var directory = Path.GetDirectoryName(assemblyPath);
        var assemblyName = Path.GetFileNameWithoutExtension(assemblyPath);
        if (string.IsNullOrWhiteSpace(directory) || string.IsNullOrWhiteSpace(assemblyName))
            return null;

        var docsRoot = Path.Combine(directory, $"{assemblyName}.docs");
        var manifestPath = Path.Combine(docsRoot, "manifest.json");
        if (!File.Exists(manifestPath))
            return null;

        try
        {
            using var stream = File.OpenRead(manifestPath);
            using var document = JsonDocument.Parse(stream);
            var root = document.RootElement;

            if (root.ValueKind != JsonValueKind.Object)
                return null;

            var formatVersion = root.TryGetProperty("formatVersion", out var formatVersionElement) &&
                                formatVersionElement.ValueKind == JsonValueKind.Number
                ? formatVersionElement.GetInt32()
                : 1;

            if (formatVersion != 1)
                return null;

            var symbolsPath = root.TryGetProperty("symbolsPath", out var symbolsPathElement) &&
                              symbolsPathElement.ValueKind == JsonValueKind.String
                ? symbolsPathElement.GetString()
                : "symbols";

            if (string.IsNullOrWhiteSpace(symbolsPath))
                return null;

            var localeRoots = ResolveLocaleRoots(root, docsRoot, symbolsPath!);
            if (localeRoots.IsDefaultOrEmpty)
                return null;

            return new MarkdownDocumentationFile(localeRoots);
        }
        catch
        {
            return null;
        }
    }

    public bool TryGetMember(string memberId, out DocumentationComment? comment)
    {
        comment = _cache.GetOrAdd(memberId, CreateDocumentationComment);
        return comment is not null;
    }

    private DocumentationComment? CreateDocumentationComment(string memberId)
    {
        foreach (var path in GetSymbolPaths(memberId))
        {
            if (!File.Exists(path))
                continue;

            try
            {
                var content = File.ReadAllText(path);
                if (string.IsNullOrWhiteSpace(content))
                    continue;

                var parsed = MarkdownDocumentationFrontMatter.Parse(content);
                if (parsed.FrontMatter.TryGetValue("xref", out var xref) &&
                    !string.Equals(xref, memberId, StringComparison.Ordinal))
                {
                    continue;
                }

                return DocumentationComment.Create(
                    DocumentationFormat.Markdown,
                    parsed.Body,
                    rawText: content);
            }
            catch
            {
                continue;
            }
        }

        return null;
    }

    private IEnumerable<string> GetSymbolPaths(string memberId)
    {
        if (memberId.Length < 3 || memberId[1] != ':')
            return [];

        var category = memberId[0].ToString();
        var encoded = DocumentationCommentIdBuilder.GetMarkdownPathHash(memberId) + ".md";
        return _symbolsRootPaths.Select(root => Path.Combine(root, category, encoded));
    }

    private static ImmutableArray<string> ResolveLocaleRoots(JsonElement root, string docsRoot, string symbolsPath)
    {
        var availableLocales = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        if (root.TryGetProperty("locales", out var localesElement) && localesElement.ValueKind == JsonValueKind.Array)
        {
            foreach (var locale in localesElement.EnumerateArray())
            {
                if (locale.ValueKind == JsonValueKind.String &&
                    !string.IsNullOrWhiteSpace(locale.GetString()))
                {
                    availableLocales.Add(locale.GetString()!);
                }
            }
        }

        if (availableLocales.Count == 0)
            return [Path.Combine(docsRoot, symbolsPath)];

        var defaultLocale = root.TryGetProperty("defaultLocale", out var defaultLocaleElement) &&
                            defaultLocaleElement.ValueKind == JsonValueKind.String &&
                            !string.IsNullOrWhiteSpace(defaultLocaleElement.GetString())
            ? defaultLocaleElement.GetString()!
            : "invariant";

        var orderedLocales = new List<string>();
        var currentCulture = System.Globalization.CultureInfo.CurrentUICulture;
        while (!string.IsNullOrWhiteSpace(currentCulture.Name))
        {
            orderedLocales.Add(currentCulture.Name);
            currentCulture = currentCulture.Parent;
        }

        orderedLocales.Add(defaultLocale);
        if (!string.Equals(defaultLocale, "invariant", StringComparison.OrdinalIgnoreCase))
            orderedLocales.Add("invariant");

        var builder = ImmutableArray.CreateBuilder<string>();
        var seen = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        foreach (var locale in orderedLocales)
        {
            if (!availableLocales.Contains(locale) || !seen.Add(locale))
                continue;

            builder.Add(Path.Combine(docsRoot, locale, symbolsPath));
        }

        return builder.ToImmutable();
    }
}
