using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal interface MacroLoweringServices
{
    Symbol? GetDeclaredSymbol(SyntaxNode declaration);
}
