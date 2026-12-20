using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class DelegateDeclarationBinder(Binder parent, NamedTypeSymbol containingType, DelegateDeclarationSyntax syntax)
    : TypeDeclarationBinder(parent, containingType, syntax);
