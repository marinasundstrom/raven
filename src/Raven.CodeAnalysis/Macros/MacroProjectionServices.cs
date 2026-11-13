using System.Collections.Immutable;
using System.Threading;

namespace Raven.CodeAnalysis.Macros;

internal interface MacroProjectionServices : MacroToolingServices
{
    SyntaxTree SyntaxTree { get; }
    ImmutableArray<MacroFragmentRegion> GetInputFragmentRegions(SyntaxNode syntax, CancellationToken cancellationToken);
    TokenTreeMacroContext CreateFragmentContext(SyntaxNode syntax, CancellationToken cancellationToken);
}
