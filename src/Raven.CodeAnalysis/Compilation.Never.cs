namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal NamedTypeSymbol NeverType
    {
        get
        {
            bool native = Options.TargetPlatform == TargetPlatform.NeoCLR;
            var name = native ? "System.Never" : "Raven.Never";
            var owner = native ? Options.MetadataImportOptions?.CoreAssemblyName ?? "System.Runtime" : "Raven.Core";
            return (AssemblyName == owner ? GetTypeByMetadataName(name) : GetTypeByMetadataName(name, owner))
                ?? (NamedTypeSymbol)ErrorTypeSymbol;
        }
    }
}

public static class NeverTypeFacts
{
    /// <summary>Identifies the canonical bottom type on either target.</summary>
    public static bool IsNever(this TypeSymbol? type) =>
        type is NamedTypeSymbol { Name: "Never", Arity: 0, ContainingType: null } &&
        (type.ContainingAssembly?.Name, type.ContainingNamespace?.ToMetadataName()) is
            ("System.Runtime", "System") or ("Raven.Core", "Raven");
}
