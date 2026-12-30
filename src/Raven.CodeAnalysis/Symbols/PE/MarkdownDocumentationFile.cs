using System.Collections.Concurrent;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Text.Json;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Symbols;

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
        if (Path.GetDirectoryName(assemblyPath) is not string directory ||
            Path.GetFileNameWithoutExtension(assemblyPath) is not string assemblyName)
            return null;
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

            if (symbolsPath is not string path || string.IsNullOrWhiteSpace(path))
                return null;

            var localeRoots = ResolveLocaleRoots(root, docsRoot, path);
            if (localeRoots.IsDefaultOrEmpty)
                return null;

            return new MarkdownDocumentationFile(localeRoots);
        }
        catch
        {
            return null;
        }
    }

    public bool TryGetMember(string memberId, [NotNullWhen(true)] out DocumentationComment? comment)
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
