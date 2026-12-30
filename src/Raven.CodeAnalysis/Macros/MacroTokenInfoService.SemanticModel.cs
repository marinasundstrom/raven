using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroTokenInfoService
{
    public static ImmutableArray<MacroTokenInfo> GetTokens(
        SemanticModel semanticModel,
        FreestandingMacroExpressionSyntax expression,
        CancellationToken cancellationToken)
        => GetTokens(semanticModel, expression, expression, cancellationToken);

    public static ImmutableArray<MacroTokenInfo> GetTokens(
        SemanticModel semanticModel,
        FreestandingMacroDeclarationSyntax declaration,
        CancellationToken cancellationToken)
        => GetTokens(semanticModel, declaration, declaration, cancellationToken);

    public static ImmutableArray<MacroTokenInfo> GetTokens(
        SemanticModel semanticModel, SyntaxNode syntax, SyntaxNode resolutionContext, CancellationToken cancellationToken)
        => GetTokens(new SemanticModelMacroToolingServices(semanticModel), syntax, resolutionContext, cancellationToken);
}
