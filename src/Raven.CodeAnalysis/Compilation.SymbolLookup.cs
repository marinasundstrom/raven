using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation : CompilationLookupServices
{
    void CompilationLookupServices.EnsureSetup() => EnsureSetup();

    SourceNamespaceSymbol? CompilationLookupServices.SourceGlobalNamespace => _sourceGlobalNamespace;

    ImmutableArray<AssemblySymbol> CompilationLookupServices.ReferencedAssemblySymbols => Module.ReferencedAssemblySymbols;

    bool CompilationLookupServices.SourceDeclarationsDeclared => SourceDeclarationsDeclared;

    bool CompilationLookupServices.IsSourceNamespaceLookupDeclarationCompletionSuppressed
        => IsSourceNamespaceLookupDeclarationCompletionSuppressed;

    void CompilationLookupServices.DeclareIndexedSourceNamespace(NamespaceSymbol? parent, string name)
        => DeclareIndexedSourceNamespace(parent, name);

    NamedTypeSymbol? CompilationLookupServices.DeclareIndexedSourceType(NamespaceSymbol? parent, string name)
        => TryDeclareIndexedSourceType(parent, name, out var type) ? type : null;

    NamedTypeSymbol? CompilationLookupServices.TryGetMetadataReferenceTypeByMetadataName(string metadataName)
        => TryGetMetadataReferenceTypeByMetadataName(metadataName);
}
