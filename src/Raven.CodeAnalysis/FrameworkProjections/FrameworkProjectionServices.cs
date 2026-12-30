namespace Raven.CodeAnalysis;

internal interface FrameworkProjectionServices
{
    NamedTypeSymbol? GetTypeByMetadataName(string name);

    bool HasExactSourceSignature(NamedTypeSymbol receiverType, string expectedSignature);

    bool HasExactProjectedSignature(MethodSymbol method, string expectedSignature);
}
