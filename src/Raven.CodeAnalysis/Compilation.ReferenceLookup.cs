using System.Collections.Concurrent;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly record struct PreferredTypeKey(string AssemblyName, string MetadataName);

    private readonly ConcurrentDictionary<string, NamedTypeSymbol?> _metadataReferenceTypeCache = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<PreferredTypeKey, NamedTypeSymbol?> _preferredMetadataTypeCache = new();

    internal NamedTypeSymbol? LookupReferenceType(NamespaceSymbol currentNamespace, string metadataName)
    {
        var qualified = currentNamespace.QualifyName(metadataName);
        return qualified == metadataName
            ? LookupReferenceType(metadataName)
            : LookupReferenceType(qualified) ?? LookupReferenceType(metadataName);
    }

    internal NamedTypeSymbol? LookupReferenceType(string metadataName)
    {
        if (_metadataReferenceTypeCache.TryGetValue(metadataName, out var cached))
            return cached;

        // A provider can reenter lookup before the remaining references have loaded.
        var resolved = FindReferenceType(metadataName);
        return IsSetupComplete ? _metadataReferenceTypeCache.GetOrAdd(metadataName, resolved) : resolved;
    }

    internal NamedTypeSymbol? LookupReferenceType(string metadataName, string preferredAssembly)
    {
        var key = new PreferredTypeKey(preferredAssembly, metadataName);
        if (_preferredMetadataTypeCache.TryGetValue(key, out var cached))
            return cached;

        NamedTypeSymbol? resolved = null;
        foreach (var assembly in _metadataReferenceSymbols.Values)
        {
            if (!string.Equals(assembly.Name, preferredAssembly, StringComparison.OrdinalIgnoreCase))
                continue;

            resolved = assembly.GetTypeByMetadataName(metadataName);
            if (resolved is not null)
                break;
        }

        return IsSetupComplete ? _preferredMetadataTypeCache.GetOrAdd(key, resolved) : resolved;
    }

    private NamedTypeSymbol? FindReferenceType(string metadataName)
    {
        var assemblies = _metadataReferenceSymbols.Values
            .OrderByDescending(assembly => GetMetadataAssemblyAffinity(metadataName, assembly.Name))
            .ThenBy(static assembly => assembly.Name, StringComparer.Ordinal);
        foreach (var assembly in assemblies)
        {
            if (assembly.GetTypeByMetadataName(metadataName) is { } type)
                return type;
        }

        return null;
    }

    private static int GetMetadataAssemblyAffinity(string metadataName, string? assemblyName)
    {
        if (string.IsNullOrWhiteSpace(assemblyName))
            return 0;

        if (metadataName.Length > assemblyName.Length && metadataName[assemblyName.Length] == '.' &&
            metadataName.StartsWith(assemblyName, StringComparison.Ordinal))
            return 1_000 + assemblyName.Length;

        // Count complete common segments without allocating two split arrays per assembly.
        var score = 0;
        var length = Math.Min(metadataName.Length, assemblyName.Length);
        for (var i = 0; i < length; i++)
        {
            if (metadataName[i] != assemblyName[i])
                return score;
            if (metadataName[i] == '.')
                score += 10;
        }

        return (length == metadataName.Length || metadataName[length] == '.') &&
               (length == assemblyName.Length || assemblyName[length] == '.') ? score + 10 : score;
    }
}
