using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Macros;

internal interface MacroTokenInfoServices : MacroToolingServices
{
    ImmutableArray<MacroFragmentRegion> GetFragmentRegions(SyntaxNode syntax, CancellationToken cancellationToken);
    Symbol CreateFragmentLocalSymbol(SyntaxNode syntax, MacroFragmentLocal local, TextSpan span);
}
