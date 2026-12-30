using System.Collections.Concurrent;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Symbols;

internal static partial class ExternalDocumentationProvider
{
    private static readonly ConcurrentDictionary<string, CachedExternalDocumentationSet> s_files =
        new(StringComparer.OrdinalIgnoreCase);

    internal static DocumentationComment? GetDocumentationComment(
        string assemblyLocation, string memberId, Func<string?>? getFallbackMemberId = null)
    {
        var fingerprint = ExternalDocumentationFingerprint.Create(assemblyLocation);
        var cached = s_files.AddOrUpdate(
            assemblyLocation,
            static (path, currentFingerprint) => CachedExternalDocumentationSet.Load(path, currentFingerprint),
            static (path, existing, currentFingerprint) => existing.Fingerprint == currentFingerprint
                ? existing
                : CachedExternalDocumentationSet.Load(path, currentFingerprint),
            fingerprint);
        if (cached.Documentation is not ExternalDocumentationSet docs)
            return null;

        var documentation = docs.GetDocumentationComment(memberId);
        if (documentation is null && getFallbackMemberId?.Invoke() is string fallbackMemberId)
            documentation = docs.GetDocumentationComment(fallbackMemberId);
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
            return new ExternalDocumentationFingerprint(
                ExternalDocumentationFileStamp.Create(assemblyPath),
                ExternalDocumentationFileStamp.Create(GetMarkdownManifestPath(assemblyPath)),
                ExternalDocumentationFileStamp.Create(Path.ChangeExtension(assemblyPath, ".xml")));
        }
    }

    private static string GetMarkdownManifestPath(string assemblyPath)
    {
        if (Path.GetDirectoryName(assemblyPath) is not string directory ||
            Path.GetFileNameWithoutExtension(assemblyPath) is not string assemblyName ||
            string.IsNullOrWhiteSpace(directory) || string.IsNullOrWhiteSpace(assemblyName))
            return string.Empty;
        return Path.Combine(directory, $"{assemblyName}.docs", "manifest.json");
    }

    private readonly record struct ExternalDocumentationFileStamp(
        bool Exists,
        long Length,
        long LastWriteTimeUtcTicks)
    {
        public static ExternalDocumentationFileStamp Create(string? path)
        {
            if (path is not string filePath || string.IsNullOrWhiteSpace(filePath))
                return default;

            try
            {
                var file = new FileInfo(filePath);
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
}
