using System;
using System.Collections.Concurrent;
using System.Collections.Immutable;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis.Metadata;

// Shared only between compilations with compatible options and references.
// Never retain a Compilation or its symbols here. The context can outlive any
// one snapshot, so individual compilations must not dispose it.
internal sealed class DotNetMetadataSession
{
    private readonly MetadataLoadContext _context;
    private readonly DotNetInterfaceMetadata _interfaceMetadata;

    private readonly DotNetMetadataInputSnapshot? _inputs;
    private readonly string? _coreAssemblyName;
    private readonly bool _hasReliableCoreDiscovery;

    private sealed class LoadedImage(Assembly value, string? simpleName)
    {
        internal Assembly Value { get; } = value;
        internal string? SimpleName { get; } = simpleName;
    }

    // Only explicit inputs validated by CanReuse get slots. A null slot is still retryable.
    private readonly ConcurrentDictionary<string, LoadedImage?> _imagesByPath = new(StringComparer.Ordinal);

    private readonly ConcurrentDictionary<Assembly, ImmutableArray<Assembly>> _resolvedReferences = new();

    private readonly ConcurrentDictionary<string, byte> _unmarkedImages = new(StringComparer.Ordinal);

    private DotNetMetadataSession(MetadataLoadContext context, string? coreAssemblyName,
        DotNetMetadataInputSnapshot? inputs, DotNetInterfaceMetadata interfaceMetadata, bool hasReliableCoreDiscovery)
    {
        _context = context;
        _interfaceMetadata = interfaceMetadata;
        _coreAssemblyName = coreAssemblyName;
        _inputs = inputs;
        _hasReliableCoreDiscovery = hasReliableCoreDiscovery;
        if (inputs is not null)
        {
            foreach (var path in inputs.GetExistingPaths())
                _imagesByPath.TryAdd(path, null);
        }
    }

    internal static DotNetMetadataSession Create(
        DotNetMetadataReferenceSet references,
        string? coreAssemblyName,
        DotNetMetadataInputSnapshot? inputs = null,
        bool hasReliableCoreDiscovery = false)
    {
        var interfaces = new DotNetInterfaceMetadata();
        return new(DotNetMetadataContextFactory.Create(references, coreAssemblyName, interfaces.Capture),
            coreAssemblyName, inputs, interfaces, hasReliableCoreDiscovery);
    }

    // Only skip scans for explicit images in this validated session.
    // Always recheck executable plugins and retry failures or identity fallbacks.
    internal bool HasCompilerPluginMarker(string path)
    {
        if (_unmarkedImages.ContainsKey(path))
            return false;

        var marker = MacroAssemblyMetadata.ReadCompilerPluginMarker(path);
        if (marker == false && _imagesByPath.TryGetValue(path, out var image) && image is not null)
            _unmarkedImages.TryAdd(path, 0);

        return marker == true;
    }

    internal ImmutableArray<DotNetInterfaceDeclaration> ReadInterfaces(System.Reflection.TypeInfo type)
        => _interfaceMetadata.Read(type, _context);

    internal string? GetDiscoveredCoreName(DotNetMetadataInputSnapshot inputs)
        => _hasReliableCoreDiscovery && _inputs?.Matches(inputs) == true ? _coreAssemblyName : null;

    internal string? GetLoadedSimpleName(string fullPath)
        => _imagesByPath.TryGetValue(fullPath, out var image) ? image?.SimpleName : null;

    internal bool CanReuse(DotNetMetadataInputSnapshot inputs, string coreAssemblyName)
        => _coreAssemblyName == coreAssemblyName && _inputs?.Matches(inputs) == true;

    internal Assembly CoreAssembly => _context.CoreAssembly!;

    // Only complete, ordered manifest resolutions belong here. Symbols stay in the loader.
    internal bool TryGetResolvedReferences(Assembly assembly, out ImmutableArray<Assembly> references)
        => _resolvedReferences.TryGetValue(assembly, out references);

    internal void RememberResolvedReferences(Assembly assembly, ImmutableArray<Assembly> references)
        => _resolvedReferences.TryAdd(assembly, references);

    internal Assembly LoadFromAssemblyName(AssemblyName identity)
        => _context.LoadFromAssemblyName(identity);

    // The fallback identity alone is not evidence of a successful path name read.
    internal Assembly LoadFromPath(string fullPath, AssemblyName? fallbackIdentity, string? simpleName = null)
    {
        var tracked = _imagesByPath.TryGetValue(fullPath, out var cached);
        if (cached is not null)
            return cached.Value;

        try
        {
            var bytes = File.ReadAllBytes(fullPath);
            var assembly = _context.LoadFromStream(new MemoryStream(bytes));
            _interfaceMetadata.Capture(assembly, bytes);
            // Publish only after capturing interfaces. Never cache identity fallback by path.
            if (tracked)
                _imagesByPath.TryUpdate(fullPath, new LoadedImage(assembly, simpleName), null);
            return assembly;
        }
        catch when (fallbackIdentity is not null)
        {
            // Preserve the existing compatibility fallback for references whose
            // path cannot be loaded directly but whose identity can be resolved.
            return _context.LoadFromAssemblyName(fallbackIdentity);
        }
    }
}
