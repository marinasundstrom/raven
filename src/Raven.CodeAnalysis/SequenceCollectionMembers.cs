using System.Collections.Generic;
using System.Linq;

namespace Raven.CodeAnalysis;

internal readonly record struct SequenceCollectionAccess(
    NamedTypeSymbol ReceiverType, MethodSymbol LengthGetter, MethodSymbol IndexerGetter)
{
    internal TypeSymbol ElementType => IndexerGetter.ReturnType;
}

internal static class SequenceCollectionMembers
{
    internal static SequenceCollectionAccess? Resolve(TypeSymbol input)
    {
        if (input is not NamedTypeSymbol type)
            return null;

        // Prefer a complete direct shape, including on structs where an interface call would box.
        if (ResolveCandidate(type) is { } direct)
            return direct;

        foreach (var inherited in type.AllInterfaces)
        {
            if (ResolveCandidate(inherited) is { } access)
                return access;
        }

        return null;
    }

    private static SequenceCollectionAccess? ResolveCandidate(NamedTypeSymbol type)
    {
        var length = FindLength(type, "Length") ?? FindLength(type, "Count");
        if (length is null)
            return null;

        foreach (var property in GetProperties(type, "Item"))
        {
            if (property.Name == "Item" && property.Parameters is [{ Type.SpecialType: SpecialType.System_Int32 }] &&
                property.GetMethod is { IsStatic: false, DeclaredAccessibility: Accessibility.Public } getter)
                return new SequenceCollectionAccess(type, length, getter);
        }

        return null;
    }

    private static MethodSymbol? FindLength(NamedTypeSymbol type, string name)
    {
        foreach (var property in GetProperties(type, name))
        {
            if (property.Name == name && property.Parameters.IsEmpty && property.Type.SpecialType == SpecialType.System_Int32 &&
                property.GetMethod is { IsStatic: false, DeclaredAccessibility: Accessibility.Public } getter)
                return getter;
        }

        return null;
    }

    // Interface collection shapes may split Count and Item across base interfaces.
    internal static IEnumerable<PropertySymbol> GetProperties(NamedTypeSymbol type, string name)
    {
        foreach (var property in type.GetMembers(name).OfType<PropertySymbol>())
            yield return property;

        if (type.TypeKind != TypeKind.Interface)
        {
            for (var owner = type.BaseType; owner is not null; owner = owner.BaseType)
                foreach (var property in owner.GetMembers(name).OfType<PropertySymbol>())
                    yield return property;
            yield break;
        }

        foreach (var inherited in type.AllInterfaces)
        {
            foreach (var property in inherited.GetMembers(name).OfType<PropertySymbol>())
                yield return property;
        }
    }
}
