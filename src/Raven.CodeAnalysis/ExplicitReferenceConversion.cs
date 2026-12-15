namespace Raven.CodeAnalysis;

internal static class ExplicitReferenceConversion
{
    internal static bool Exists(TypeSymbol source, TypeSymbol destination)
    {
        if (source.IsValueType || destination.IsValueType || source.MetadataIdentityEquals(destination))
            return false;

        var comparer = SymbolEqualityComparer.Default;
        if (source.SpecialType == SpecialType.System_Object || SemanticFacts.IsDerivedFrom(destination, source, comparer))
            return true;

        if (source is NamedTypeSymbol { TypeKind: TypeKind.Interface } contract)
        {
            // A runtime array type test cannot establish a fixed length.
            if (destination is ArrayTypeSymbol array)
                return !array.IsFixedArray && SemanticFacts.ImplementsInterface(array, contract, comparer);

            // One runtime object may implement unrelated interfaces.
            if (destination.TypeKind == TypeKind.Interface || destination.SpecialType == SpecialType.System_Object)
                return true;

            return destination is NamedTypeSymbol named &&
                (named is { TypeKind: TypeKind.Class, IsClosed: false } ||
                 SemanticFacts.ImplementsInterface(named, contract, comparer));
        }

        return destination is NamedTypeSymbol { TypeKind: TypeKind.Interface } target &&
            (source is NamedTypeSymbol { TypeKind: TypeKind.Class, IsClosed: false } ||
             SemanticFacts.ImplementsInterface(source, target, comparer));
    }
}
