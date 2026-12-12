using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Text.RegularExpressions;

namespace Raven.CodeAnalysis;

public static class EditorConfigDiagnosticOptions
{
    private const string EditorConfigFileName = ".editorconfig";
    private const string DiagnosticSeverityPrefix = "dotnet_diagnostic.";
    private const string DiagnosticSeveritySuffix = ".severity";
    private const string AnalyzerSeverityKey = "dotnet_analyzer_diagnostic.severity";

    public static CompilationOptions ApplyDiagnosticSeverityOptions(
        CompilationOptions options,
        string? projectOrSourcePath,
        IEnumerable<string?> sourceFilePaths)
    {
        ArgumentNullException.ThrowIfNull(options);
        return ApplySeverities(options, LoadDiagnosticSeverityOptions(projectOrSourcePath, sourceFilePaths));
    }

    private static CompilationOptions ApplySeverities(
        CompilationOptions options,
        ImmutableDictionary<string, ReportDiagnostic> diagnostics)
        => diagnostics.Count == 0
            ? options
            : options.WithExactSpecificDiagnosticOptions(options.SpecificDiagnosticOptions.SetItems(diagnostics));

    public static CompilationOptions ApplyOptions(
        CompilationOptions options,
        string? projectOrSourcePath,
        IEnumerable<string?> sourceFilePaths)
    {
        ArgumentNullException.ThrowIfNull(options);
        var generated = ImmutableDictionary.CreateBuilder<string, bool>(StringComparer.OrdinalIgnoreCase);
        var diagnostics = LoadOptions(projectOrSourcePath, sourceFilePaths, generated, loadSeverity: true);
        var result = ApplySeverities(options, diagnostics);
        var generatedCode = generated.ToImmutable();
        return GeneratedCodeOptionsEqual(result.GeneratedCodeOptions, generatedCode)
            ? result
            : result.WithGeneratedCodeOptions(generatedCode);
    }

    public static ImmutableDictionary<string, ReportDiagnostic> LoadDiagnosticSeverityOptions(
        string? projectOrSourcePath,
        IEnumerable<string?> sourceFilePaths)
        => LoadOptions(projectOrSourcePath, sourceFilePaths, null, loadSeverity: true);

    public static ImmutableDictionary<string, bool> LoadGeneratedCodeOptions(
        string? projectOrSourcePath,
        IEnumerable<string?> sourceFilePaths)
    {
        var generated = ImmutableDictionary.CreateBuilder<string, bool>(StringComparer.OrdinalIgnoreCase);
        LoadOptions(projectOrSourcePath, sourceFilePaths, generated, loadSeverity: false);
        return generated.ToImmutable();
    }

    private static ImmutableDictionary<string, ReportDiagnostic> LoadOptions(
        string? projectOrSourcePath,
        IEnumerable<string?> sourceFilePaths,
        IDictionary<string, bool>? generated,
        bool loadSeverity)
    {
        ArgumentNullException.ThrowIfNull(sourceFilePaths);
        var paths = new List<string>();
        var seen = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        foreach (var path in sourceFilePaths)
        {
            if (string.IsNullOrWhiteSpace(path))
                continue;

            var fullPath = Path.GetFullPath(path);
            if (seen.Add(fullPath))
                paths.Add(fullPath);
        }

        var hasSources = paths.Count != 0;
        if (!hasSources)
        {
            if (!loadSeverity || string.IsNullOrWhiteSpace(projectOrSourcePath))
                return ImmutableDictionary<string, ReportDiagnostic>.Empty;

            var anchor = Path.GetFullPath(projectOrSourcePath);
            var directory = Directory.Exists(anchor) ? anchor : Path.GetDirectoryName(anchor);
            if (string.IsNullOrWhiteSpace(directory))
                return ImmutableDictionary<string, ReportDiagnostic>.Empty;

            paths.Add(Path.Combine(directory, "__editorconfig__" + RavenFileExtensions.Raven));
        }

        var merged = loadSeverity ? ImmutableDictionary.CreateBuilder<string, ReportDiagnostic>(StringComparer.OrdinalIgnoreCase) : null;
        var directories = new Dictionary<string, List<ParsedEditorConfig>>(StringComparer.Ordinal);
        foreach (var sourcePath in paths)
        {
            var directory = Path.GetDirectoryName(sourcePath) ?? string.Empty;
            if (!directories.TryGetValue(directory, out var files))
            {
                files = DiscoverApplicableEditorConfigs(directory);
                directories.Add(directory, files);
            }

            var properties = LoadPropertiesForSourcePath(sourcePath, files);
            // The synthetic path supplies project defaults but is never a source file.
            if (hasSources && generated is not null &&
                properties.TryGetValue("generated_code", out var value) &&
                bool.TryParse(value, out var isGenerated))
                generated[sourcePath] = isGenerated;

            if (merged is null)
                continue;

            foreach (var pair in properties)
            {
                if (TryParseDiagnosticOption(pair.Key, pair.Value, out var id, out var option))
                    merged[id] = option;
            }
        }

        return merged?.ToImmutable() ?? ImmutableDictionary<string, ReportDiagnostic>.Empty;
    }

    private static ImmutableDictionary<string, string> LoadPropertiesForSourcePath(string sourcePath, List<ParsedEditorConfig> applicableFiles)
    {
        if (applicableFiles.Count == 0)
            return ImmutableDictionary<string, string>.Empty;

        var result = ImmutableDictionary.CreateBuilder<string, string>(StringComparer.OrdinalIgnoreCase);
        var fileName = Path.GetFileName(sourcePath);
        foreach (var file in applicableFiles)
        {
            var relativePath = NormalizePath(Path.GetRelativePath(file.DirectoryPath, sourcePath));

            foreach (var section in file.Sections)
            {
                if (!section.IsMatch(relativePath, fileName))
                    continue;

                foreach (var (key, value) in section.Properties)
                    result[key] = value;
            }
        }

        return result.ToImmutable();
    }

    private static bool GeneratedCodeOptionsEqual(
        ImmutableDictionary<string, bool> left,
        ImmutableDictionary<string, bool> right)
    {
        if (left.Count != right.Count)
            return false;

        foreach (var pair in left)
        {
            if (!right.TryGetValue(pair.Key, out var value) || value != pair.Value)
                return false;
        }

        return true;
    }

    private static List<ParsedEditorConfig> DiscoverApplicableEditorConfigs(string? directory)
    {
        var files = new List<ParsedEditorConfig>();
        while (!string.IsNullOrWhiteSpace(directory))
        {
            var filePath = Path.Combine(directory, EditorConfigFileName);
            if (File.Exists(filePath))
            {
                var parsed = ParseEditorConfig(filePath, directory);
                files.Add(parsed);
                if (parsed.IsRoot)
                    break;
            }

            var parent = Directory.GetParent(directory);
            directory = parent?.FullName;
        }

        files.Reverse();
        return files;
    }

    private static ParsedEditorConfig ParseEditorConfig(string filePath, string directoryPath)
    {
        var sections = new List<EditorConfigSection>();
        var isRoot = false;
        EditorConfigSectionBuilder? currentSection = null;

        foreach (var rawLine in File.ReadLines(filePath))
        {
            var line = rawLine.Trim();
            if (line.Length == 0 || line.StartsWith('#') || line.StartsWith(';'))
                continue;

            if (line.StartsWith('[') && line.EndsWith(']') && line.Length >= 2)
            {
                if (currentSection is not null)
                    sections.Add(currentSection.Build());

                var pattern = line[1..^1].Trim();
                currentSection = new EditorConfigSectionBuilder(pattern);
                continue;
            }

            var splitIndex = line.IndexOf('=');
            if (splitIndex < 0)
                splitIndex = line.IndexOf(':');
            if (splitIndex <= 0)
                continue;

            var key = line[..splitIndex].Trim();
            var value = line[(splitIndex + 1)..].Trim();

            if (currentSection is null)
            {
                if (key.Equals("root", StringComparison.OrdinalIgnoreCase) &&
                    bool.TryParse(value, out var rootValue) &&
                    rootValue)
                {
                    isRoot = true;
                }

                continue;
            }

            currentSection.Properties[key] = value;
        }

        if (currentSection is not null)
            sections.Add(currentSection.Build());

        return new ParsedEditorConfig(directoryPath, isRoot, sections);
    }

    private static bool TryParseDiagnosticOption(string key, string value, out string diagnosticId, out ReportDiagnostic option)
    {
        if (key.Equals(AnalyzerSeverityKey, StringComparison.OrdinalIgnoreCase))
        {
            diagnosticId = "*";
            return TryParseSeverity(value, out option);
        }

        if (!key.StartsWith(DiagnosticSeverityPrefix, StringComparison.OrdinalIgnoreCase) ||
            !key.EndsWith(DiagnosticSeveritySuffix, StringComparison.OrdinalIgnoreCase))
        {
            diagnosticId = string.Empty;
            option = default;
            return false;
        }

        var idStart = DiagnosticSeverityPrefix.Length;
        var idLength = key.Length - DiagnosticSeverityPrefix.Length - DiagnosticSeveritySuffix.Length;
        if (idLength <= 0)
        {
            diagnosticId = string.Empty;
            option = default;
            return false;
        }

        diagnosticId = key.Substring(idStart, idLength).Trim();
        if (diagnosticId.Length == 0)
        {
            option = default;
            return false;
        }

        return TryParseSeverity(value, out option);
    }

    private static bool TryParseSeverity(string value, out ReportDiagnostic option)
    {
        switch (value.Trim().ToLowerInvariant())
        {
            case "none":
            case "suppress":
                option = ReportDiagnostic.Suppress;
                return true;
            case "silent":
            case "hidden":
                option = ReportDiagnostic.Hidden;
                return true;
            case "suggestion":
            case "info":
                option = ReportDiagnostic.Info;
                return true;
            case "warning":
            case "warn":
                option = ReportDiagnostic.Warn;
                return true;
            case "error":
                option = ReportDiagnostic.Error;
                return true;
            case "default":
                option = ReportDiagnostic.Default;
                return true;
            default:
                option = default;
                return false;
        }
    }

    private static string NormalizePath(string path)
        => path.Replace('\\', '/');

    private sealed record ParsedEditorConfig(string DirectoryPath, bool IsRoot, IReadOnlyList<EditorConfigSection> Sections);

    private sealed class EditorConfigSectionBuilder
    {
        public EditorConfigSectionBuilder(string pattern)
        {
            Pattern = pattern;
            Properties = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        }

        public string Pattern { get; }

        public Dictionary<string, string> Properties { get; }

        public EditorConfigSection Build()
            => new(Pattern, Properties.ToImmutableDictionary(StringComparer.OrdinalIgnoreCase));
    }

    private sealed class EditorConfigSection
    {
        private readonly bool _matchRelativePath;
        private readonly ImmutableArray<Regex> _matchers;

        public EditorConfigSection(string pattern, ImmutableDictionary<string, string> properties)
        {
            var normalized = NormalizePath(pattern.Trim());
            _matchRelativePath = normalized.Contains('/');
            Properties = properties;
            _matchers = BuildMatchers(normalized);
        }

        public ImmutableDictionary<string, string> Properties { get; }

        public bool IsMatch(string relativePath, string fileName)
        {
            var target = _matchRelativePath ? relativePath : fileName;
            foreach (var regex in _matchers)
            {
                if (regex.IsMatch(target))
                    return true;
            }

            return false;
        }

        private static ImmutableArray<Regex> BuildMatchers(string pattern)
        {
            if (pattern.Length == 0)
                return ImmutableArray<Regex>.Empty;

            var expanded = ExpandBraces(pattern)
                .Distinct(StringComparer.Ordinal)
                .Select(static p => new Regex($"^{ConvertGlobToRegex(p)}$", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant))
                .ToImmutableArray();

            return expanded;
        }

        private static IEnumerable<string> ExpandBraces(string pattern)
        {
            var openIndex = pattern.IndexOf('{');
            if (openIndex < 0)
                return [pattern];

            var closeIndex = FindMatchingBrace(pattern, openIndex);
            if (closeIndex <= openIndex)
                return [pattern];

            var prefix = pattern[..openIndex];
            var suffix = pattern[(closeIndex + 1)..];
            var content = pattern[(openIndex + 1)..closeIndex];
            var alternatives = SplitBraceAlternatives(content);

            var results = new List<string>();
            foreach (var alternative in alternatives)
            {
                foreach (var expanded in ExpandBraces(prefix + alternative + suffix))
                    results.Add(expanded);
            }

            return results;
        }

        private static int FindMatchingBrace(string pattern, int openIndex)
        {
            var depth = 0;
            for (var i = openIndex; i < pattern.Length; i++)
            {
                if (pattern[i] == '{')
                    depth++;
                else if (pattern[i] == '}')
                {
                    depth--;
                    if (depth == 0)
                        return i;
                }
            }

            return -1;
        }

        private static IEnumerable<string> SplitBraceAlternatives(string content)
        {
            var parts = new List<string>();
            var depth = 0;
            var start = 0;

            for (var i = 0; i < content.Length; i++)
            {
                var ch = content[i];
                if (ch == '{')
                {
                    depth++;
                    continue;
                }

                if (ch == '}')
                {
                    depth--;
                    continue;
                }

                if (ch == ',' && depth == 0)
                {
                    parts.Add(content[start..i]);
                    start = i + 1;
                }
            }

            parts.Add(content[start..]);
            return parts;
        }

        private static string ConvertGlobToRegex(string pattern)
        {
            var normalized = NormalizePath(pattern);
            if (normalized.StartsWith('/'))
                normalized = normalized[1..];

            var regex = new System.Text.StringBuilder();
            for (var i = 0; i < normalized.Length; i++)
            {
                var ch = normalized[i];
                if (ch == '*')
                {
                    var isDoubleStar = i + 1 < normalized.Length && normalized[i + 1] == '*';
                    if (isDoubleStar)
                    {
                        var hasTrailingSlash = i + 2 < normalized.Length && normalized[i + 2] == '/';
                        regex.Append(hasTrailingSlash ? "(?:.*/)?" : ".*");
                        i += hasTrailingSlash ? 2 : 1;
                        continue;
                    }

                    regex.Append("[^/]*");
                    continue;
                }

                if (ch == '?')
                {
                    regex.Append("[^/]");
                    continue;
                }

                regex.Append(Regex.Escape(ch.ToString()));
            }

            return regex.ToString();
        }
    }
}
