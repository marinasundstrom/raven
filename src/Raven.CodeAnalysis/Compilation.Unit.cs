using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal static NamedTypeSymbol? SelectRuntimeUnitType(
        RuntimeUnitContract contract, AssemblySymbol? source, ImmutableArray<AssemblySymbol> references)
    {
        var owner = source;
        if (owner?.Name != contract.AssemblyName)
        {
            owner = null;
            foreach (var reference in references)
            {
                if (reference.Name == contract.AssemblyName)
                {
                    owner = reference;
                    break;
                }
            }
        }

        // Source lookup can fall back to references during declaration. Never
        // cache that fallback as the representation of a different owner.
        var selected = owner?.GetTypeByMetadataName(contract.TypeName);
        return selected?.ContainingAssembly?.Name == contract.AssemblyName ? selected : null;
    }

    internal static SourceNamespaceSymbol CreateSystemNamespace(
        SourceModuleSymbol module, SourceNamespaceSymbol global, ImmutableArray<BaseNamespaceDeclarationSyntax> declarations)
    {
        var locations = new Location[declarations.Length];
        var references = new SyntaxReference[declarations.Length];
        for (var i = 0; i < declarations.Length; i++)
        {
            locations[i] = declarations[i].GetLocation();
            references[i] = declarations[i].GetReference();
        }

        return new SourceNamespaceSymbol(module, "System", module.ContainingAssembly, null, global, locations, references);
    }
}
