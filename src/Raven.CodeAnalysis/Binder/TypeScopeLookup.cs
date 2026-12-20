using System.Collections.Generic;
using System.Linq;

namespace Raven.CodeAnalysis;

internal static class TypeScopeLookup
{
    internal static TypeSymbol? LocalType(NamedTypeSymbol owner, string name)
    {
        if (owner.Name == name)
            return owner;

        foreach (var parameter in owner.TypeParameters)
            if (parameter.Name == name)
                return parameter;

        return owner.GetTypeMembers(name).FirstOrDefault();
    }

    internal static IEnumerable<Symbol> Members(Binder binder, NamedTypeSymbol owner, string name, bool includeParent)
    {
        if (owner.TypeKind == TypeKind.Interface)
        {
            // Share inherited interfaces, object members and signature filtering with explicit receivers.
            foreach (var member in new SymbolQuery(name, owner).Lookup(binder))
                yield return member;
        }
        else
        {
            var overrides = new OverrideLookup();
            for (var current = owner; current is not null; current = current.BaseType)
            {
                foreach (var member in current.GetMembers(name))
                {
                    if (SymbolQuery.IsExplicitInterfaceImplementation(member))
                        continue;
                    if (member is MethodSymbol method && !overrides.TryInclude(method))
                        continue;

                    yield return member;
                }
            }
        }

        if (includeParent && binder.ParentBinder is { } parent)
            foreach (var symbol in parent.LookupSymbols(name))
                yield return symbol;
    }
}
