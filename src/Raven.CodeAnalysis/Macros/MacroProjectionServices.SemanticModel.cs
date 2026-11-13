using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal sealed partial class SemanticModelMacroToolingServices : MacroProjectionServices
{
    public SyntaxTree SyntaxTree => semanticModel.SyntaxTree;

    public ImmutableArray<MacroFragmentRegion> GetInputFragmentRegions(SyntaxNode syntax, CancellationToken cancellationToken)
        => semanticModel.GetMacroInputSnapshotCore(syntax, cancellationToken).FragmentRegions;

    public TokenTreeMacroContext CreateFragmentContext(
        SyntaxNode syntax,
        CancellationToken cancellationToken)
        => syntax switch
        {
            FreestandingMacroExpressionSyntax expression => new TokenTreeMacroContext(
                semanticModel.Compilation,
                semanticModel,
                expression,
                cancellationToken),
            FreestandingMacroDeclarationSyntax declaration => new TokenTreeMacroContext(
                semanticModel.Compilation,
                semanticModel,
                declaration,
                cancellationToken),
            FreestandingMacroMemberDeclarationSyntax member => new TokenTreeMacroContext(
                semanticModel.Compilation,
                semanticModel,
                member,
                cancellationToken),
            _ => throw new InvalidOperationException("Unsupported macro fragment carrier.")
        };

}
