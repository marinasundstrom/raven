using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal sealed class SemanticModelMacroToolingServices(SemanticModel semanticModel) : MacroToolingServices
{
    public bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        => ((MacroResolutionServices)semanticModel.Compilation).TryResolveFreestandingMacro(context, name, out macro, out isAmbiguous);

    public TokenTreeMacroContext CreateTokenTreeContext(FreestandingMacroInvocation invocation, IMacroDefinition macro, CancellationToken cancellationToken)
        => new(semanticModel.Compilation, semanticModel, invocation, macro, cancellationToken);

    public FreestandingMacroExpansionResult? GetFreestandingMacroExpansion(SyntaxNode syntax, CancellationToken cancellationToken)
        => semanticModel.GetFreestandingMacroExpansion(syntax, cancellationToken);
}
