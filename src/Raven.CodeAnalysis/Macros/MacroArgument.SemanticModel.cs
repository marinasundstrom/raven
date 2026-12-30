using System;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

public sealed partial class MacroArgument
{
    public MacroArgument(ArgumentSyntax syntax, SemanticModel semanticModel)
        : this(syntax, CreateServices(syntax, semanticModel))
    {
    }

    public MacroArgument(ExpressionSyntax syntax, SemanticModel semanticModel)
        : this(syntax, CreateServices(syntax, semanticModel))
    {
    }

    private static MacroArgumentServices CreateServices(SyntaxNode? syntax, SemanticModel semanticModel)
    {
        ArgumentNullException.ThrowIfNull(syntax);
        ArgumentNullException.ThrowIfNull(semanticModel);
        return new SemanticModelMacroServices(semanticModel.Compilation, semanticModel);
    }
}
