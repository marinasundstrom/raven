using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface SourceNamespaceServices
{
    SourceNamespaceSymbol SourceGlobalNamespace { get; }
    SourceDeclarationIndex SourceDeclarationIndex { get; }
}

public partial class Compilation
{
    internal static ImmutableArray<FunctionStatementSyntax> GetNamespaceFunctionDeclarations(
        SourceNamespaceServices services, NamespaceSymbol namespaceSymbol, string name)
        => string.IsNullOrEmpty(name)
            ? []
            : services.SourceDeclarationIndex.GetNamespaceFunctions(GetNamespaceMetadataName(namespaceSymbol), name);

    internal void DeclareIndexedSourceNamespace(SourceNamespaceServices services, NamespaceSymbol? parent, string name)
    {
        var parentName = parent is null ? string.Empty : GetNamespaceMetadataName(parent);
        var metadataName = parentName.Length == 0 ? name : parentName + "." + name;
        if (services.SourceDeclarationIndex.ContainsNamespace(metadataName))
            GetOrCreateNamespaceSymbol(services, metadataName);
    }

    internal SourceNamespaceSymbol GetOrCreateNamespaceSymbol(SourceNamespaceServices services, string? ns)
    {
        // Source declarations must never attach to the merged metadata view.
        var current = services.SourceGlobalNamespace;
        if (string.IsNullOrEmpty(ns))
            return current;

        foreach (var part in ns.Split('.', StringSplitOptions.RemoveEmptyEntries))
        {
            var candidate = current.LookupNamespace(part);
            var next = candidate as SourceNamespaceSymbol;
            if (candidate is not null && next is null)
                next = current.GetMembers(part).OfType<SourceNamespaceSymbol>().FirstOrDefault();

            if (next is null)
            {
                var parentName = GetNamespaceMetadataName(current);
                var metadataName = parentName.Length == 0 ? part : parentName + "." + part;
                var declarations = services.SourceDeclarationIndex.GetNamespaceDeclarations(metadataName);
                var (locations, references) = GetNamespaceDeclarationSites(declarations);
                // The symbol constructor registers the child with its parent.
                next = new SourceNamespaceSymbol(part, current, current, locations, references);
                InvalidateNamespaceSymbolLookupCache();
            }

            current = next;
        }

        return current;
    }

    private static (Location[], SyntaxReference[]) GetNamespaceDeclarationSites(ImmutableArray<BaseNamespaceDeclarationSyntax> declarations)
    {
        if (declarations.IsEmpty)
            return (Array.Empty<Location>(), Array.Empty<SyntaxReference>());

        var locations = new Location[declarations.Length];
        var references = new SyntaxReference[declarations.Length];
        for (var i = 0; i < declarations.Length; i++)
        {
            locations[i] = declarations[i].GetLocation();
            references[i] = declarations[i].GetReference();
        }

        return (locations, references);
    }
}
