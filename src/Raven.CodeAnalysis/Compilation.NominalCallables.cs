using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal static NamedTypeSymbol? GetNominalCallableTarget(NamedTypeSymbol type) => NominalCallables.Target(type);

    internal static bool IsNominalCallable(NamedTypeSymbol type) => NominalCallables.IsNominalCallable(type);

    public static string FormatNominalCallableSignature(NominalCallableDeclarationSyntax node) => NominalCallables.Format(node);

    public static string? GetNominalCallableSignature(TypeSymbol type) => NominalCallables.Signature(type);
}
