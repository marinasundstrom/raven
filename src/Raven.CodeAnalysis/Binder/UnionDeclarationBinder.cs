using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class UnionDeclarationBinder(Binder parent, NamedTypeSymbol containingType, UnionDeclarationSyntax syntax)
    : TypeDeclarationBinder(parent, containingType, syntax);
