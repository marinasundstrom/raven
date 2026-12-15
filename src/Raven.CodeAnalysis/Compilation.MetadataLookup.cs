using System.Collections.Concurrent;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal interface SourceTypeLookupServices
{
    CliRuntimeContract Runtime { get; }
    NamedTypeSymbol? LookupSourceType(string name, bool typesOnly);
}

internal interface MetadataTypeLookupServices : SourceTypeLookupServices
{
    bool IsDeclaringSourceTypes { get; }
    NamedTypeSymbol? LookupMacroType(string name);
    NamedTypeSymbol GetSpecialType(SpecialType specialType);
}

public partial class Compilation : MetadataTypeLookupServices
{
    private readonly record struct ScopedTypeKey(string NamespaceName, string MetadataName);

    private readonly ConcurrentDictionary<string, NamedTypeSymbol?> _metadataTypeCache = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<ScopedTypeKey, NamedTypeSymbol?> _scopedMetadataTypeCache = new();

    CliRuntimeContract SourceTypeLookupServices.Runtime => _target.RuntimeContract;

    bool MetadataTypeLookupServices.IsDeclaringSourceTypes => _isDeclaringSourceTypes;

    NamedTypeSymbol? SourceTypeLookupServices.LookupSourceType(string name, bool typesOnly)
    {
        if (typesOnly)
            EnsureSourceTypeDeclarationsDeclared();
        else
            EnsureSourceTypesInitialized();
        return Assembly.GetTypeByMetadataName(name);
    }

    NamedTypeSymbol? MetadataTypeLookupServices.LookupMacroType(string name)
    {
        EnsureMacroSignatureCompilation();
        return _macroSignatureCompilation?.GetTypeByMetadataName(name);
    }

    internal NamedTypeSymbol? LookupMetadataType(MetadataTypeLookupServices services, string metadataName)
    {
        // A provider can query its dependencies before there is a source module.
        if (_sourceModule is null)
            return LookupReferenceType(metadataName);

        if (MetadataTypePolicy.UsesSourceCore(Options) &&
            services.LookupSourceType(metadataName, typesOnly: true) is { } sourceCore)
            return sourceCore;

        var special = MetadataTypePolicy.GetSelectedSpecialType(services.Runtime, Options.MetadataImportOptions, metadataName);
        if (special != SpecialType.None)
            return services.GetSpecialType(special) is { TypeKind: not TypeKind.Error } selected ? selected : null;

        if (_metadataTypeCache.TryGetValue(metadataName, out var cached))
            return cached;

        var declaring = services.IsDeclaringSourceTypes;
        var resolved = declaring ? null : services.LookupSourceType(metadataName, typesOnly: false);
        if (resolved is null && MacroSyntaxTrees.Length != 0)
            resolved = services.LookupMacroType(metadataName);
        resolved ??= LookupReferenceType(metadataName);

        // A lookup that skipped source declarations cannot establish a final result.
        return !declaring && IsSetupComplete ? _metadataTypeCache.GetOrAdd(metadataName, resolved) : resolved;
    }

    internal NamedTypeSymbol? LookupMetadataType(MetadataTypeLookupServices services, NamespaceSymbol scope, string metadataName)
    {
        var prefix = scope.IsGlobalNamespace ? null : scope.ToMetadataName();
        if (string.IsNullOrEmpty(prefix))
            return LookupMetadataType(services, metadataName);

        var key = new ScopedTypeKey(prefix, metadataName);
        if (_scopedMetadataTypeCache.TryGetValue(key, out var cached))
            return cached;

        var publish = IsSetupComplete && !services.IsDeclaringSourceTypes;
        var qualified = string.IsNullOrEmpty(metadataName) ? prefix : string.Concat(prefix, ".", metadataName);
        var resolved = LookupMetadataType(services, qualified) ?? LookupMetadataType(services, metadataName);
        return publish ? _scopedMetadataTypeCache.GetOrAdd(key, resolved) : resolved;
    }

    internal NamedTypeSymbol? LookupMetadataType(MetadataTypeLookupServices services, string metadataName, string preferredAssembly)
    {
        if (MetadataTypePolicy.UsesSourceCore(Options) && preferredAssembly == AssemblyName)
            return _sourceModule is null ? null : services.LookupSourceType(metadataName, typesOnly: true);

        return LookupReferenceType(metadataName, preferredAssembly);
    }
}
