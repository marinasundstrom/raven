using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Symbols;

internal sealed class SynthesizedDefaultConstructorSymbol(NamedTypeSymbol type, TypeSymbol unit,
    bool isStatic = false, SyntaxNode? declaration = null)
    : SourceMethodSymbol(isStatic ? ".cctor" : ".ctor", unit, [], type, type, type.ContainingNamespace?.AsSourceNamespace(),
        [declaration?.GetLocation() ?? type.Locations.FirstOrDefault() ?? Location.None],
        (declaration?.GetReference() ?? type.DeclaringSyntaxReferences.FirstOrDefault()) is { } reference ? [reference] : [],
        isStatic: isStatic, methodKind: isStatic ? MethodKind.StaticConstructor : MethodKind.Constructor,
        declaredAccessibility: isStatic ? Accessibility.Private :
            type.IsAbstract ? Accessibility.ProtectedAndProtected : Accessibility.Public)
{
    public override bool IsImplicitlyDeclared => true;

    // The syntax reference provides a source location, but its comment belongs to the type.
    public override DocumentationComment? GetDocumentationComment() => null;
}
