using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class PointerConversion
{
    internal static Conversion Classify(TypeSymbol source, TypeSymbol destination)
    {
        if (source is PointerTypeSymbol)
        {
            // Identity is handled first by the caller. Only erasure to void is implicit.
            if (destination is PointerTypeSymbol target)
                return new Conversion(isImplicit: target.PointedAtType.SpecialType == SpecialType.System_Void, isPointer: true);

            return IsPointerInteger(destination.SpecialType) ? new Conversion(isPointer: true) : Conversion.None;
        }

        if (destination is PointerTypeSymbol pointer)
        {
            return source switch
            {
                AddressTypeSymbol address => FromElement(address.ReferencedType, pointer.PointedAtType, true),
                RefTypeSymbol reference => FromElement(reference.ElementType, pointer.PointedAtType, true),
                _ when IsPointerInteger(source.SpecialType) => new Conversion(isPointer: true),
                _ => Conversion.None
            };
        }

        return source is AddressTypeSymbol location && destination is RefTypeSymbol byRef
            ? FromElement(location.ReferencedType, byRef.ElementType, false)
            : Conversion.None;
    }

    private static bool IsPointerInteger(SpecialType type) =>
        type is SpecialType.System_IntPtr or SpecialType.System_UIntPtr ||
        (type != SpecialType.System_Char && NumericConversion.IsFixedIntegral(type));

    private static Conversion FromElement(TypeSymbol from, TypeSymbol to, bool pointer)
    {
        if (!StandardConversion.Unalias(from).MetadataIdentityEquals(StandardConversion.Unalias(to)))
            return Conversion.None;

        return new Conversion(isImplicit: true, isPointer: pointer, isAlias: from.IsAlias || to.IsAlias);
    }
}
