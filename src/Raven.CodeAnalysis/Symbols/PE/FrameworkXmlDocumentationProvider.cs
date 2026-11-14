using System.Collections.Concurrent;
using System.Reflection;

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
