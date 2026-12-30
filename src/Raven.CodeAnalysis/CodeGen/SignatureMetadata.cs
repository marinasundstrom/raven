using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class SignatureMetadata
{
    internal static List<byte>? NullableFlags(TypeSymbol type)
    {
        var flags = new List<byte>();
        CollectFlags(type, flags);
        return flags.Contains(2) ? flags : null;
    }

    private static void CollectFlags(TypeSymbol type, List<byte> flags)
    {
        switch (type)
        {
            case RefTypeSymbol reference:
                CollectFlags(reference.ElementType, flags);
                return;
            case AddressTypeSymbol address:
                CollectFlags(address.ReferencedType, flags);
                return;
            case PointerTypeSymbol pointer:
                CollectFlags(pointer.PointedAtType, flags);
                return;
            case NullableTypeSymbol nullable:
                if (nullable.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
                    CollectValueFlags(nullable.UnderlyingType, flags);
                else
                    CollectReferenceFlags(nullable.UnderlyingType, 2, flags);
                return;
        }

        if (type.IsValueType)
            CollectValueFlags(type, flags);
        else
            CollectReferenceFlags(type, 1, flags);
    }

    private static void CollectValueFlags(TypeSymbol type, List<byte> flags)
    {
        // Nullability follows physical ValueTuple arguments, including each Rest slot.
        if (type is TupleTypeSymbol tuple)
            type = tuple.UnderlyingTupleType;

        if (type is not NamedTypeSymbol named)
            return;

        var arguments = Arguments(named);
        if (arguments.IsDefaultOrEmpty)
            return;

        flags.Add(0);
        foreach (var argument in arguments)
            CollectFlags(argument, flags);
    }

    private static void CollectReferenceFlags(TypeSymbol type, byte flag, List<byte> flags)
    {
        flags.Add(flag);
        if (type is ArrayTypeSymbol array)
            CollectFlags(array.ElementType, flags);
        else if (type is NamedTypeSymbol named)
        {
            foreach (var argument in Arguments(named))
                CollectFlags(argument, flags);
        }
    }

    private static ImmutableArray<TypeSymbol> Arguments(NamedTypeSymbol type)
        => type is ConstructedNamedTypeSymbol constructed ? constructed.GetAllTypeArguments() : type.TypeArguments;

    internal static byte[] SingleFlag(byte flag) => [1, 0, flag, 0, 0];

    internal static byte[] FlagArray(List<byte> flags)
    {
        // CLI prolog, little-endian array length, elements and zero named arguments.
        var count = flags.Count;
        var blob = new byte[count + 8];
        blob[0] = 1;
        blob[2] = (byte)count;
        blob[3] = (byte)(count >> 8);
        blob[4] = (byte)(count >> 16);
        blob[5] = (byte)(count >> 24);
        flags.CopyTo(blob, 6);
        return blob;
    }

    internal static string?[]? TupleNames(TypeSymbol? type)
    {
        if (type is null)
            return null;

        var names = new List<string?>();
        var visiting = new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance);
        return CollectNames(type, names, visiting) ? names.ToArray() : null;
    }

    private static bool CollectNames(TypeSymbol type, List<string?> names, HashSet<TypeSymbol> visiting)
    {
        if (!visiting.Add(type))
            return false;

        try
        {
            switch (type)
            {
                case RefTypeSymbol reference:
                    return CollectNames(reference.ElementType, names, visiting);
                case NullableTypeSymbol nullable:
                    return CollectNames(nullable.UnderlyingType, names, visiting);
                case ArrayTypeSymbol array:
                    return CollectNames(array.ElementType, names, visiting);
                case PointerTypeSymbol pointer:
                    return CollectNames(pointer.PointedAtType, names, visiting);
                case AddressTypeSymbol address:
                    return CollectNames(address.ReferencedType, names, visiting);
                case NamedTypeSymbol { TypeKind: TypeKind.Tuple } tuple:
                    return CollectTupleNames(tuple, names, visiting);
                case NamedTypeSymbol named:
                    var found = false;
                    foreach (var argument in Arguments(named))
                        found |= CollectNames(argument, names, visiting);
                    return found;
                default:
                    return false;
            }
        }
        finally
        {
            visiting.Remove(type);
        }
    }

    private static bool CollectTupleNames(NamedTypeSymbol tuple, List<string?> names, HashSet<TypeSymbol> visiting)
    {
        var elements = tuple.TupleElements;
        if (elements.IsDefaultOrEmpty)
            return false;

        var found = false;
        for (var i = 0; i < elements.Length; i++)
        {
            var name = elements[i].Name;
            var explicitName = !string.IsNullOrEmpty(name) && name != $"Item{i + 1}";
            names.Add(explicitName ? name : null);
            found |= explicitName;
        }

        // Logical names precede nested names. Rest tuples contribute unnamed slots.
        var hasRest = tuple is TupleTypeSymbol { UnderlyingTupleType: { } storage } &&
            (storage.ConstructedFrom ?? storage).SpecialType == SpecialType.System_ValueTuple_TRest;
        for (var i = 0; i < elements.Length; i++)
        {
            if (hasRest && i > 0 && i % 7 == 0)
            {
                for (var remaining = i; remaining < elements.Length; remaining++)
                    names.Add(null);
            }

            found |= CollectNames(elements[i].Type, names, visiting);
        }

        return found;
    }
}
