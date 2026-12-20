using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class InterfaceDeclarationBinder(Binder parent, NamedTypeSymbol containingType, InterfaceDeclarationSyntax syntax)
    : TypeDeclarationBinder(parent, containingType, syntax);
