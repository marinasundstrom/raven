using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class NamespaceMemberLookup
{
    internal static ImmutableArray<Symbol> Lookup(NamespaceSymbol owner, NamedTypeSymbol? synthesized, string? name)
    {
        var direct = name is null ? owner.GetMembers() : owner.GetMembers(name);
        var members = ImmutableArray.CreateBuilder<Symbol>();
        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var member in direct)
        {
            if (member is MethodSymbol { IsStatic: true } or FieldSymbol { IsConst: true } &&
                member.ContainingType is null && seen.Add(member.GetLookupIdentityKey()))
                members.Add(member);
        }

        HashSet<NamedTypeSymbol>? containers = null;
        if (synthesized is not null)
        {
            containers = new HashSet<NamedTypeSymbol>(SymbolEqualityComparer.Default) { synthesized };
            AddMembers(synthesized, name, members, seen);
        }

        // A named search still needs containers with unrelated names.
        var candidates = name is null ? direct : owner.GetMembers();
        foreach (var candidate in candidates)
        {
            if (candidate is not NamedTypeSymbol type || !IsContainer(type))
                continue;

            containers ??= new HashSet<NamedTypeSymbol>(SymbolEqualityComparer.Default);
            if (containers.Add(type))
                AddMembers(type, name, members, seen);
        }

        return members.DrainToImmutable();
    }

    private static void AddMembers(NamedTypeSymbol container, string? name,
        ImmutableArray<Symbol>.Builder members, HashSet<string> seen)
    {
        var synthesized = container is SynthesizedNamespaceMembersClassSymbol;
        var candidates = name is null ? container.GetMembers() : container.GetMembers(name);
        foreach (var member in candidates)
        {
            if ((synthesized || member.IsStatic) && seen.Add(member.GetLookupIdentityKey()))
                members.Add(member);
        }
    }

    internal static bool IsContainer(NamedTypeSymbol type)
    {
        if (type is SynthesizedNamespaceMembersClassSymbol)
            return true;

        foreach (var reference in type.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is not BaseTypeDeclarationSyntax declaration)
                continue;

            foreach (var list in declaration.AttributeLists)
            {
                foreach (var attribute in list.Attributes)
                {
                    if (GetSimpleName(attribute.Name) is "TopLevel" or "TopLevelAttribute")
                        return true;
                }
            }
        }

        return type is INamespaceMemberContainer { IsNamespaceMemberContainer: true };
    }

    private static string GetSimpleName(NameSyntax name)
        => name switch
        {
            IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
            GenericNameSyntax generic => generic.Identifier.ValueText,
            QualifiedNameSyntax qualified => GetSimpleName(qualified.Right),
            _ => name.ToString()
        };
}
