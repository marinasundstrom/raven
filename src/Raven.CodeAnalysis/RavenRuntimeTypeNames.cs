namespace Raven.CodeAnalysis;

internal static class RavenRuntimeTypeNames
{
    public const string StructuredDisplayInterface = "Raven.Runtime.CompilerServices.IRavenStructuredDisplay";

    public static NamedTypeSymbol? GetStructuredDisplayInterface(Compilation compilation)
    {
        var marker = compilation.TryGetMetadataReferenceTypeByMetadataName(StructuredDisplayInterface)
            ?? compilation.GetTypeByMetadataName(StructuredDisplayInterface);
        return marker is { TypeKind: TypeKind.Interface } ? marker : null;
    }
}
