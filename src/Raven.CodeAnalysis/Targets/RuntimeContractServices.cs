using System.Collections.Generic;

namespace Raven.CodeAnalysis.Targets;

// Semantic inputs to target policy. Compilation owns lookup, source completion
// and runtime selection; target contracts do not retain snapshot symbols.
internal interface RuntimeContractServices : IntrinsicTypeServices
{
    string AssemblyName { get; }

    IEnumerable<AssemblySymbol> ReferencedAssemblySymbols { get; }

    NamespaceSymbol GlobalNamespace { get; }

    NamedTypeSymbol? GetTypeByMetadataName(string metadataName);

    string? GetSourceObjectRootError();

    NamedTypeSymbol? ResolveRuntimeSelfType();

    void EnsureSourceDeclarationsComplete();
}
