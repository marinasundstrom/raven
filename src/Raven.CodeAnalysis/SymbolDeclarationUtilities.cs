using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class SymbolDeclarationUtilities
{
    public static bool HasDeclaringSyntax(Symbol symbol, SyntaxNode syntax)
    {
        foreach (var reference in symbol.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() == syntax)
                return true;
        }

        return false;
    }

    public static bool HasDeclaringSpan(Symbol symbol, SyntaxNode syntax)
    {
        foreach (var reference in symbol.DeclaringSyntaxReferences)
        {
            if (reference.SyntaxTree == syntax.SyntaxTree && reference.Span == syntax.Span)
                return true;
        }

        return false;
    }
}
