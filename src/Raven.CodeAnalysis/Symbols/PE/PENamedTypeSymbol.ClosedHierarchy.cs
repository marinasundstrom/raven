using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PENamedTypeSymbol
{
    private void EnsureClosedHierarchyMetadata()
    {
        if (_isSealedHierarchy is not null)
            return;

        var permittedTypes = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        var isSealedHierarchy = PEClosedHierarchyMetadata.TryReadTypeNames(_typeInfo, ContainingAssembly as ReflectionAssemblySymbol, out var permittedTypeNames);

        if (isSealedHierarchy)
        {
            foreach (var permittedTypeName in permittedTypeNames)
            {
                var metadataName = PEClosedHierarchyMetadata.GetUnqualifiedMetadataName(permittedTypeName);
                if (_typeInfo.Assembly.GetType(
                        metadataName,
                        throwOnError: false,
                        ignoreCase: false) is { } type &&
                    _reflectionTypeLoader.ResolveType(type) is NamedTypeSymbol permittedType)
                {
                    permittedTypes.Add(permittedType);
                }
            }
        }

        _permittedDirectSubtypes = permittedTypes
            .Distinct(SymbolEqualityComparer.Default)
            .OfType<NamedTypeSymbol>()
            .ToImmutableArray();
        _isSealedHierarchy = isSealedHierarchy;
    }
}
