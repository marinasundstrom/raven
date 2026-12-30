using System;
using System.Collections.Concurrent;
using System.Collections.Immutable;
using System.IO;
using System.Reflection;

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

    // Only explicit inputs validated by CanReuse get slots. A null slot is still retryable.
    private readonly ConcurrentDictionary<string, Assembly?> _imagesByPath = new(StringComparer.Ordinal);

    private DotNetMetadataSession(MetadataLoadContext context, string? coreAssemblyName, DotNetMetadataInputSnapshot? inputs, DotNetInterfaceMetadata interfaceMetadata)
    {
        _context = context;
        _interfaceMetadata = interfaceMetadata;
        _coreAssemblyName = coreAssemblyName;
        _inputs = inputs;
        if (inputs is not null)
        {
            foreach (var path in inputs.GetExistingPaths())
                _imagesByPath.TryAdd(path, null);
        }
    }

    internal static DotNetMetadataSession Create(
        DotNetMetadataReferenceSet references,
        string? coreAssemblyName,
        DotNetMetadataInputSnapshot? inputs = null)
    {
        var interfaces = new DotNetInterfaceMetadata();
        return new(DotNetMetadataContextFactory.Create(references, coreAssemblyName, interfaces.Capture),
            coreAssemblyName, inputs, interfaces);
    }

    internal ImmutableArray<DotNetInterfaceDeclaration> ReadInterfaces(System.Reflection.TypeInfo type)
        => _interfaceMetadata.Read(type, _context);

    internal bool CanReuse(DotNetMetadataInputSnapshot inputs, string coreAssemblyName)
        => _coreAssemblyName == coreAssemblyName && _inputs?.Matches(inputs) == true;

    internal Assembly CoreAssembly => _context.CoreAssembly!;

    internal Assembly LoadFromAssemblyName(AssemblyName identity)
        => _context.LoadFromAssemblyName(identity);

    internal Assembly LoadFromPath(string fullPath, AssemblyName? fallbackIdentity)
    {
        var tracked = _imagesByPath.TryGetValue(fullPath, out var cached);
        if (cached is not null)
            return cached;

        try
        {
            var bytes = File.ReadAllBytes(fullPath);
            var assembly = _context.LoadFromStream(new MemoryStream(bytes));
            _interfaceMetadata.Capture(assembly, bytes);
            // Publish only after capturing interfaces. Never cache identity fallback by path.
            if (tracked)
                _imagesByPath.TryUpdate(fullPath, assembly, null);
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
