namespace Raven.CodeAnalysis;

internal static class NamespaceImportFacts
{
    // Source namespaces can be indexed before their symbols have been created.
    internal static bool Exists(Compilation compilation, string metadataName) =>
        compilation.SymbolLookup.GetNamespace(metadataName) is not null ||
        compilation.SourceDeclarationIndex.ContainsNamespace(metadataName);
}
