using System.Threading;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroEmbeddedLanguageProjectionService
{
    public static bool TryFindInvocationAtPosition(SemanticModel semanticModel, int position,
        CancellationToken cancellationToken, out SyntaxNode? syntax, out SyntaxNode? resolutionContext)
        => TryFindInvocationAtPosition(new SemanticModelMacroToolingServices(semanticModel), position,
            cancellationToken, out syntax, out resolutionContext);

    public static MacroEmbeddedLanguageProjection? GetProjection(SemanticModel semanticModel,
        SyntaxNode syntax, CancellationToken cancellationToken)
        => GetProjection(semanticModel, syntax, syntax, cancellationToken);

    public static MacroEmbeddedLanguageProjection? GetProjection(SemanticModel semanticModel,
        SyntaxNode syntax, SyntaxNode resolutionContext, CancellationToken cancellationToken)
        => GetProjection(new SemanticModelMacroToolingServices(semanticModel), syntax, resolutionContext, cancellationToken);
}
