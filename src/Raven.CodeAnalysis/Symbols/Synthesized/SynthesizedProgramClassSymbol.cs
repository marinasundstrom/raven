namespace Raven.CodeAnalysis.Symbols;

sealed partial class SynthesizedProgramClassSymbol(
    EntryPointServices services,
    NamespaceSymbol containingNamespace,
    Location[] location,
    SyntaxReference[] syntaxReferences)
    : SourceNamedTypeSymbol("Program", services.GetSpecialType(SpecialType.System_Object), TypeKind.Class,
        containingNamespace, null, containingNamespace, location, syntaxReferences,
        isStatic: true, declaredAccessibility: Accessibility.Internal), TypeSymbol
{
    internal EntryPointServices Services { get; } = services;

    public override AssemblySymbol ContainingAssembly => ContainingSymbol!.ContainingAssembly!;

    public override ModuleSymbol ContainingModule => ContainingSymbol!.ContainingModule!;

    public override bool IsStatic => true;

    public override bool IsImplicitlyDeclared => true;
}
