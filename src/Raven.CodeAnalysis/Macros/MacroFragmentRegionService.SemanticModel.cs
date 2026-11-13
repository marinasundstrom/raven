using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroFragmentRegionService
{
    public static ImmutableArray<MacroFragmentRegion> GetFragmentRegions(
        SemanticModel semanticModel,
        FreestandingMacroExpressionSyntax expression,
        CancellationToken cancellationToken)
        => GetFragmentRegions(semanticModel, expression, expression, cancellationToken);

    public static ImmutableArray<MacroFragmentRegion> GetFragmentRegions(
        SemanticModel semanticModel,
        FreestandingMacroDeclarationSyntax declaration,
        CancellationToken cancellationToken)
        => GetFragmentRegions(semanticModel, declaration, declaration, cancellationToken);

    public static ImmutableArray<MacroFragmentRegion> GetFragmentRegions(
        SemanticModel semanticModel, SyntaxNode syntax, SyntaxNode resolutionContext, CancellationToken cancellationToken)
        => GetFragmentRegions(new SemanticModelMacroToolingServices(semanticModel), syntax, resolutionContext, cancellationToken);
}
