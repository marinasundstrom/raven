namespace Raven.CodeAnalysis;

internal static class ErasedValueConversion
{
    // Both binding and portable lowering must compare this owner to the selected Object owner.
    internal static AssemblySymbol? CarrierOwner(string? metadataName, TypeSymbol source, TypeSymbol destination) =>
        metadataName is not null &&
        source is NamedTypeSymbol { IsValueType: true, Arity: 0 } carrier &&
        carrier.ToFullyQualifiedMetadataName() == metadataName &&
        destination.SpecialType != SpecialType.System_Void &&
        destination.TypeKind is not (TypeKind.Error or TypeKind.Pointer) &&
        destination is not NamedTypeSymbol { IsRefLikeType: true }
            ? carrier.ContainingAssembly : null;
}
