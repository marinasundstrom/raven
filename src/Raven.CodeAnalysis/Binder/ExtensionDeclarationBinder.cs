using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class ExtensionDeclarationBinder(Binder parent, NamedTypeSymbol containingType, ExtensionDeclarationSyntax syntax)
    : TypeDeclarationBinder(parent, containingType, syntax);
