using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

sealed partial class SynthesizedNamespaceMembersClassSymbol(
    IntrinsicTypeServices services,
    NamespaceSymbol containingNamespace,
    Location[] locations,
    SyntaxReference[] syntaxReferences,
    bool usesNativeMemberIdentity = false)
    : SourceNamedTypeSymbol(MetadataTypeName, services.GetSpecialType(SpecialType.System_Object), TypeKind.Class,
        containingNamespace, null, containingNamespace, locations, syntaxReferences,
        isStatic: true, declaredAccessibility: Accessibility.Public), TypeSymbol, ICliRuntimeNamespaceContainer
{
    internal bool UsesNativeMemberIdentity { get; } = usesNativeMemberIdentity;

    bool ICliRuntimeNamespaceContainer.IsRuntimeNamespaceContainer => true;

    public const string MetadataTypeName = "NamespaceMembers";

    public override AssemblySymbol ContainingAssembly => ContainingSymbol!.ContainingAssembly!;

    public override ModuleSymbol ContainingModule => ContainingSymbol!.ContainingModule!;

    public override bool IsImplicitlyDeclared => true;
}
