namespace Raven.CodeAnalysis;

public static class NeverTypeFacts
{
    /// <summary>Identifies the canonical bottom type on either target.</summary>
    public static bool IsNever(this TypeSymbol? type) =>
        type is NamedTypeSymbol { Name: "Never", Arity: 0, ContainingType: null } &&
        (type.ContainingAssembly?.Name, type.ContainingNamespace?.ToMetadataName()) is
            ("System.Runtime", "System") or ("Raven.Core", "Raven");
}
