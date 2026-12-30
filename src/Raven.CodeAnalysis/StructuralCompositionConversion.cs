using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class StructuralCompositionConversion
{
    internal static Conversion Classify(StandardConversionServices host, TypeSymbol source, TypeSymbol destination)
    {
        // Adding reference nullability is safe. Dropping it cannot prove membership.
        if (destination is NullableTypeSymbol nullable)
            destination = nullable.UnderlyingType;
        if (source is LiteralTypeSymbol literal)
            source = literal.UnderlyingType;

        if (source is StructuralUnionTypeSymbol sourceUnion && destination.IsValueType &&
            ContainsExact(sourceUnion, destination))
            return new Conversion(isUnboxing: true);

        if (source.IsValueType && source is not StructuralUnionTypeSymbol &&
            destination is StructuralUnionTypeSymbol targetUnion && ContainsExact(targetUnion, source))
            return new Conversion(isImplicit: true, isBoxing: true);

        if (!IsSupported(source) || !IsSupported(destination))
            return Conversion.None;

        if (HasMembership(host, source, destination))
            return new Conversion(isImplicit: true, isReference: true);

        // A projection shared by all alternatives wins over explicit extraction.
        if (source is StructuralUnionTypeSymbol union && destination.IsReferenceType && ContainsExact(union, destination))
            return new Conversion(isReference: true);

        return Conversion.None;
    }

    private static bool ContainsExact(StructuralUnionTypeSymbol union, TypeSymbol type)
    {
        foreach (var alternative in union.ConstituentTypes)
            if (SymbolEqualityComparer.Default.Equals(type, alternative))
                return true;

        return false;
    }

    private static bool HasMembership(StandardConversionServices host, TypeSymbol source, TypeSymbol destination)
    {
        if (SymbolEqualityComparer.Default.Equals(source, destination))
            return true;

        if (source is StructuralUnionTypeSymbol alternatives)
        {
            foreach (var alternative in alternatives.ConstituentTypes)
                if (!HasMembership(host, alternative, destination))
                    return false;

            return true;
        }

        if (destination is IntersectionTypeSymbol required)
        {
            foreach (var bound in required.ConstituentTypes)
                if (!HasMembership(host, source, bound))
                    return false;

            return true;
        }

        if (destination is StructuralUnionTypeSymbol choices)
        {
            foreach (var choice in choices.ConstituentTypes)
                if (HasMembership(host, source, choice))
                    return true;

            return false;
        }

        if (source is IntersectionTypeSymbol known)
        {
            foreach (var bound in known.ConstituentTypes)
                if (HasMembership(host, bound, destination))
                    return true;

            return false;
        }

        // Boxing and user-defined conversions need not preserve the same reference.
        return source.IsReferenceType && (destination.SpecialType == SpecialType.System_Object ||
            ImplicitReferenceConversion.Exists(host, source, destination));
    }

    private static bool IsSupported(TypeSymbol type) => type switch
    {
        StructuralUnionTypeSymbol union => AllSupported(union.ConstituentTypes),
        IntersectionTypeSymbol intersection => AllSupported(intersection.ConstituentTypes),
        NamedTypeSymbol named => (named.IsReferenceType || named.IsValueType) && !named.ContainsErrorType(),
        _ => false
    };

    private static bool AllSupported(ImmutableArray<TypeSymbol> types)
    {
        foreach (var type in types)
            if (!IsSupported(type))
                return false;

        return true;
    }
}
