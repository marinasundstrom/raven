using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class EnumDeclarationBinder(Binder parent, NamedTypeSymbol containingType, EnumDeclarationSyntax syntax)
    : TypeDeclarationBinder(parent, containingType, syntax);
