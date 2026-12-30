namespace Raven.CodeAnalysis;

internal interface StandardConversionServices
{
    Conversion ClassifyStandard(TypeSymbol source, TypeSymbol destination);
}

internal static class StandardConversion
{
    // Unconstrained type parameters can be instantiated with value types.
    internal static bool SupportsVariance(TypeSymbol type) =>
        type is not TypeParameterSymbol parameter || parameter.IsReferenceType;

    internal static TypeSymbol Unalias(TypeSymbol type)
    {
        while (type.IsAlias && type.UnderlyingSymbol is TypeSymbol underlying)
            type = underlying;
        return type;
    }
}

internal static class ArrayConversion
{
    internal static Conversion Classify(StandardConversionServices host, ArrayTypeSymbol source,
        ArrayTypeSymbol destination, bool allowCovariance)
    {
        if (source.Rank != destination.Rank || source.IsSZArray != destination.IsSZArray)
            return Conversion.None;

        var length = destination.FixedLength;
        var sameLength = source.FixedLength == length;
        if (!sameLength && length is not null)
            return Conversion.None;

        var from = source.ElementType;
        var to = destination.ElementType;
        if (from.IsValueType || to.IsValueType)
        {
            if (!StandardConversion.Unalias(from).MetadataIdentityEquals(StandardConversion.Unalias(to)))
                return Conversion.None;

            return new Conversion(isImplicit: true, isIdentity: sameLength, isReference: !sameLength,
                isAlias: from.IsAlias || to.IsAlias);
        }

        // Narrowing tests the actual array type. It never converts individual elements.
        var element = host.ClassifyStandard(from, to);
        if (!element.IsIdentity && (!allowCovariance || !element.IsReference ||
            !StandardConversion.SupportsVariance(from) || !StandardConversion.SupportsVariance(to)))
            return Conversion.None;

        var identity = sameLength && element.IsIdentity;
        return new Conversion(isImplicit: element.IsImplicit, isIdentity: identity, isReference: !identity,
            isAlias: element.IsAlias);
    }
}
