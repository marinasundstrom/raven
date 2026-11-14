using System.Collections.Generic;
using System.Linq;

namespace Raven.CodeAnalysis;

internal static class SequenceCollectionMembers
{
    // Interface collection shapes may split Count and Item across base interfaces.
    internal static IEnumerable<PropertySymbol> GetProperties(NamedTypeSymbol type, string name)
    {
        foreach (var property in type.GetMembers(name).OfType<PropertySymbol>())
            yield return property;

        if (type.TypeKind != TypeKind.Interface)
            yield break;

        foreach (var inherited in type.AllInterfaces)
        {
            foreach (var property in inherited.GetMembers(name).OfType<PropertySymbol>())
                yield return property;
        }
    }
}
