using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroCompletionService
{
    public static bool TryGetCompletions(
        SemanticModel semanticModel,
        SyntaxNode syntax,
        int position,
        CancellationToken cancellationToken,
        out ImmutableArray<CompletionItem> completions)
        => TryGetCompletions(
            semanticModel,
            syntax,
            syntax,
            position,
            cancellationToken,
            out completions);

    public static bool TryGetCompletions(
        SemanticModel semanticModel, SyntaxNode syntax, SyntaxNode resolutionContext, int position,
        CancellationToken cancellationToken, out ImmutableArray<CompletionItem> completions)
        => TryGetCompletions(new SemanticModelMacroToolingServices(semanticModel), syntax, resolutionContext,
            position, cancellationToken, out completions);
}
