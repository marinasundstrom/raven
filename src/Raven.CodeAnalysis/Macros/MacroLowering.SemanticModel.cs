using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroLowering
{
    public static SyntaxTree Lower(SyntaxTree syntaxTree, SemanticModel semanticModel)
        => Lower(syntaxTree, new SemanticModelMacroLoweringServices(semanticModel));
}

internal sealed class SemanticModelMacroLoweringServices(SemanticModel semanticModel) : MacroLoweringServices
{
    public Symbol? GetDeclaredSymbol(SyntaxNode declaration) => semanticModel.GetDeclaredSymbol(declaration);
}
