namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroSignatureHelpService
{
    public static MacroSignatureHelp? GetSignatureHelp(SemanticModel semanticModel, int position)
        => GetSignatureHelp(new SemanticModelMacroToolingServices(semanticModel), position);
}
