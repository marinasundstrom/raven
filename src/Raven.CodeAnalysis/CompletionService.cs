using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

/// <summary>
/// Provides completion items for a given position in a syntax tree.
/// </summary>
public class CompletionService
{
    internal readonly record struct CompletionComputation(
        ImmutableArray<CompletionItem> Items,
        double SemanticModelMs,
        double ProviderMs,
        bool UsedFallback,
        string? FailureType);

    internal static readonly ImmutableArray<string> BasicKeywords =
    [
        "if", "else", "while", "for", "return", "let", "var", "const", "new", "true", "false", "null"
    ];

    /// <summary>
    /// Gets the completion items available at the specified position.
    /// </summary>
    /// <param name="compilation">The compilation that contains the syntax tree.</param>
    /// <param name="syntaxTree">The syntax tree being queried.</param>
    /// <param name="position">The position within the syntax tree.</param>
    /// <returns>A sequence of completion items applicable at the position.</returns>
    public IEnumerable<CompletionItem> GetCompletions(Compilation compilation, SyntaxTree syntaxTree, int position)
    {
        // Completion requests typically originate from the caret position which
        // lies *after* the character that triggered completion.  Because
        // FindToken looks for the token that contains the provided position and
        // token spans are end-exclusive, passing the caret position directly
        // results in the token to the right being returned.  Adjust the search
        // position to ensure the token to the left of the caret is used.
        var searchPosition = Math.Max(0, position - 1);
        var sourceText = syntaxTree.GetText();
        var content = sourceText.ToString();
        var isWhitespaceOnlyLinePosition = IsWhitespaceOnlyLinePosition(content, position);
        while (searchPosition > 0 &&
               searchPosition < content.Length &&
               char.IsWhiteSpace(content[searchPosition]))
            searchPosition--;
        var token = syntaxTree.GetRoot().FindToken(searchPosition);
        try
        {
            var semanticModel = compilation.GetSemanticModel(syntaxTree);

            return GetCompletions(
                token,
                semanticModel,
                position,
                isWhitespaceOnlyLinePosition,
                CancellationToken.None);
        }
        catch
        {
            // Keep completion usable in lightweight/editor scenarios where semantic setup
            // may fail (for example, missing metadata references).
            return GetBasicKeywordCompletions(token, position);
        }
    }

    public IEnumerable<CompletionItem> GetCompletions(SemanticModel semanticModel, int position)
    {
        var syntaxTree = semanticModel.SyntaxTree;
        var searchPosition = Math.Max(0, position - 1);
        var sourceText = syntaxTree.GetText();
        var content = sourceText.ToString();
        var isWhitespaceOnlyLinePosition = IsWhitespaceOnlyLinePosition(content, position);
        while (searchPosition > 0 &&
               searchPosition < content.Length &&
               char.IsWhiteSpace(content[searchPosition]))
        {
            searchPosition--;
        }

        var token = syntaxTree.GetRoot().FindToken(searchPosition);
        try
        {
            return GetCompletions(
                token,
                semanticModel,
                position,
                isWhitespaceOnlyLinePosition,
                CancellationToken.None);
        }
        catch
        {
            return GetBasicKeywordCompletions(token, position);
        }
    }

    private static bool IsWhitespaceOnlyLinePosition(string content, int position)
    {
        if ((uint)position > (uint)content.Length)
            return false;

        for (var i = position - 1; i >= 0; i--)
        {
            var ch = content[i];
            if (ch is ' ' or '\t')
                continue;

            if (ch is '\r' or '\n')
                return true;

            return false;
        }

        return true;
    }

    /// <summary>
    /// Gets the completion items available at the specified position asynchronously.
    /// </summary>
    /// <param name="compilation">The compilation that contains the syntax tree.</param>
    /// <param name="syntaxTree">The syntax tree being queried.</param>
    /// <param name="position">The position within the syntax tree.</param>
    /// <param name="cancellationToken">Token used to cancel the operation.</param>
    /// <returns>A materialized set of completion items applicable at the position.</returns>
    public async Task<ImmutableArray<CompletionItem>> GetCompletionsAsync(
        Compilation compilation,
        SyntaxTree syntaxTree,
        int position,
        CancellationToken cancellationToken = default)
    {
        return (await GetCompletionsWithMetricsAsync(compilation, syntaxTree, position, cancellationToken).ConfigureAwait(false)).Items;
    }

    public async Task<ImmutableArray<CompletionItem>> GetCompletionsAsync(
        SemanticModel semanticModel,
        int position,
        CancellationToken cancellationToken = default)
    {
        return (await GetCompletionsWithMetricsAsync(semanticModel, position, cancellationToken).ConfigureAwait(false)).Items;
    }

    internal async Task<CompletionComputation> GetCompletionsWithMetricsAsync(
        Compilation compilation,
        SyntaxTree syntaxTree,
        int position,
        CancellationToken cancellationToken = default)
    {
        return await Task.Run(
                () => GetCompletionsWithMetrics(compilation, syntaxTree, position, cancellationToken),
                cancellationToken)
            .ConfigureAwait(false);
    }

    internal async Task<CompletionComputation> GetCompletionsWithMetricsAsync(
        SemanticModel semanticModel,
        int position,
        CancellationToken cancellationToken = default)
    {
        return await Task.Run(
                () => GetCompletionsWithMetrics(semanticModel, position, cancellationToken),
                cancellationToken)
            .ConfigureAwait(false);
    }

    internal bool TryGetImportDirectiveCompletionsWithMetrics(
        Compilation compilation,
        SyntaxTree syntaxTree,
        int position,
        out CompletionComputation completion)
    {
        var providerStopwatch = System.Diagnostics.Stopwatch.StartNew();
        if (!ImportCompletion.TryGet(compilation, syntaxTree, position, out var items))
        {
            providerStopwatch.Stop();
            completion = default;
            return false;
        }

        providerStopwatch.Stop();
        completion = new CompletionComputation(
            items,
            SemanticModelMs: 0,
            ProviderMs: providerStopwatch.Elapsed.TotalMilliseconds,
            UsedFallback: false,
            FailureType: null);
        return true;
    }

    internal CompletionComputation GetCompletionsWithMetrics(Compilation compilation, SyntaxTree syntaxTree, int position)
        => GetCompletionsWithMetrics(compilation, syntaxTree, position, CancellationToken.None);

    private CompletionComputation GetCompletionsWithMetrics(
        Compilation compilation,
        SyntaxTree syntaxTree,
        int position,
        CancellationToken cancellationToken)
    {
        cancellationToken.ThrowIfCancellationRequested();
        var semanticModelMs = 0d;
        var semanticModelStopwatch = System.Diagnostics.Stopwatch.StartNew();
        var semanticModel = compilation.GetSemanticModel(syntaxTree);
        semanticModelStopwatch.Stop();
        semanticModelMs = semanticModelStopwatch.Elapsed.TotalMilliseconds;

        return GetCompletionsWithMetrics(semanticModel, position, semanticModelMs, cancellationToken);
    }

    internal CompletionComputation GetCompletionsWithMetrics(SemanticModel semanticModel, int position)
        => GetCompletionsWithMetrics(semanticModel, position, CancellationToken.None);

    private CompletionComputation GetCompletionsWithMetrics(
        SemanticModel semanticModel,
        int position,
        CancellationToken cancellationToken)
        => GetCompletionsWithMetrics(semanticModel, position, semanticModelMs: 0d, cancellationToken);

    private CompletionComputation GetCompletionsWithMetrics(
        SemanticModel semanticModel,
        int position,
        double semanticModelMs,
        CancellationToken cancellationToken)
    {
        cancellationToken.ThrowIfCancellationRequested();
        var searchPosition = Math.Max(0, position - 1);
        var syntaxTree = semanticModel.SyntaxTree;
        var sourceText = syntaxTree.GetText();
        var content = sourceText.ToString();
        var isWhitespaceOnlyLinePosition = IsWhitespaceOnlyLinePosition(content, position);
        while (searchPosition > 0 &&
               searchPosition < content.Length &&
               char.IsWhiteSpace(content[searchPosition]))
        {
            searchPosition--;
        }

        var token = syntaxTree.GetRoot().FindToken(searchPosition);
        var providerMs = 0d;

        try
        {
            var providerStopwatch = System.Diagnostics.Stopwatch.StartNew();
            var items = GetCompletions(
                    token,
                    semanticModel,
                    position,
                    isWhitespaceOnlyLinePosition,
                    cancellationToken)
                .ToImmutableArray();
            providerStopwatch.Stop();
            providerMs = providerStopwatch.Elapsed.TotalMilliseconds;

            return new CompletionComputation(items, semanticModelMs, providerMs, UsedFallback: false, FailureType: null);
        }
        catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
        {
            throw;
        }
        catch (Exception ex)
        {
            var fallbackStopwatch = System.Diagnostics.Stopwatch.StartNew();
            var items = GetBasicKeywordCompletions(token, position).ToImmutableArray();
            fallbackStopwatch.Stop();
            providerMs += fallbackStopwatch.Elapsed.TotalMilliseconds;
            return new CompletionComputation(items, semanticModelMs, providerMs, UsedFallback: true, ex.GetType().Name);
        }
    }

    private static IEnumerable<CompletionItem> GetCompletions(
        SyntaxToken token,
        SemanticModel semanticModel,
        int position,
        bool forceInsertionAtCaret,
        CancellationToken cancellationToken)
    {
        var hasMacroFragment = TryGetMacroFragmentToken(
            token,
            semanticModel,
            position,
            cancellationToken,
            out var fragmentToken,
            out var invocation,
            out var resolutionContext,
            out var fragmentLocals);
        if (hasMacroFragment)
        {
            return CompletionProvider.GetCompletionsForMacroFragment(
                fragmentToken,
                semanticModel,
                invocation!,
                fragmentLocals,
                position,
                forceInsertionAtCaret || fragmentToken.Kind == SyntaxKind.None);
        }

        if (invocation is not null && resolutionContext is not null &&
            MacroCompletionService.TryGetCompletions(
                semanticModel,
                invocation,
                resolutionContext,
                position,
                cancellationToken,
                out var macroCompletions))
        {
            return macroCompletions;
        }

        return CompletionProvider.GetCompletions(
            token,
            semanticModel,
            position,
            forceInsertionAtCaret: forceInsertionAtCaret);
    }

    private static bool TryGetMacroFragmentToken(
        SyntaxToken token,
        SemanticModel semanticModel,
        int position,
        CancellationToken cancellationToken,
        out SyntaxToken fragmentToken,
        out SyntaxNode? invocation,
        out SyntaxNode? resolutionContext,
        out ImmutableArray<MacroFragmentLocal> fragmentLocals)
    {
        fragmentToken = default;
        fragmentLocals = ImmutableArray<MacroFragmentLocal>.Empty;
        resolutionContext = null;
        invocation = token.Parent?.AncestorsAndSelf()
            .FirstOrDefault(static node =>
                node is FreestandingMacroExpressionSyntax { TokenTree: not null } or
                    FreestandingMacroDeclarationSyntax { TokenTree: not null } or
                    FreestandingMacroMemberDeclarationSyntax { TokenTree: not null });
        if (invocation is null)
            return false;
        resolutionContext = invocation;

        var region = semanticModel.GetMacroInputSnapshotCore(invocation, cancellationToken).FindFragmentRegion(position);
        if (region is null)
            return false;
        fragmentLocals = region.Locals;

        var context = invocation switch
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
        SyntaxNode fragment = ParseMacroFragment(context, region);

        for (var nestingDepth = 0; nestingDepth < 16; nestingDepth++)
        {
            var nestedSearchPosition = Math.Clamp(position - 1, fragment.FullSpan.Start, fragment.FullSpan.End);
            var nestedToken = fragment.FindToken(nestedSearchPosition);
            var nestedInvocation = nestedToken.Parent?.AncestorsAndSelf()
                .OfType<FreestandingMacroExpressionSyntax>()
                .FirstOrDefault(candidate => candidate.TokenTree?.Span.Contains(nestedSearchPosition) == true);
            if (nestedInvocation is null)
                break;

            var nestedRegion = MacroFragmentRegionService.GetFragmentRegions(
                    semanticModel,
                    nestedInvocation,
                    invocation,
                    cancellationToken)
                .Where(candidate => candidate.Span.Length == 0
                    ? position == candidate.Span.Start
                    : position >= candidate.Span.Start && position <= candidate.Span.End)
                .OrderBy(static candidate => candidate.Span.Length)
                .FirstOrDefault();
            if (nestedRegion is null)
            {
                invocation = nestedInvocation;
                return false;
            }

            fragmentLocals = fragmentLocals
                .Concat(nestedRegion.Locals)
                .GroupBy(static local => local.Name, StringComparer.Ordinal)
                .Select(static group => group.Last())
                .ToImmutableArray();
            var nestedContext = new TokenTreeMacroContext(
                semanticModel.Compilation,
                semanticModel,
                nestedInvocation,
                cancellationToken);
            fragment = ParseMacroFragment(nestedContext, nestedRegion);
        }

        var searchPosition = Math.Clamp(position - 1, fragment.FullSpan.Start, fragment.FullSpan.End);
        fragmentToken = fragment.FindToken(searchPosition);
        if (fragmentToken.Kind == SyntaxKind.None)
            fragmentToken = fragment.GetFirstToken(includeZeroWidth: true);

        return true;
    }

    private static SyntaxNode ParseMacroFragment(
        TokenTreeMacroContext context,
        MacroFragmentRegion region)
        => region.Kind switch
        {
            MacroFragmentKind.Expression => context.ParseExpression(region.BodyRelativeSpan),
            MacroFragmentKind.Statement => context.ParseStatement(region.BodyRelativeSpan),
            MacroFragmentKind.Type => context.ParseType(region.BodyRelativeSpan),
            MacroFragmentKind.Pattern => context.ParsePattern(region.BodyRelativeSpan),
            MacroFragmentKind.MemberDeclaration => context.ParseMemberDeclaration(region.BodyRelativeSpan),
            MacroFragmentKind.Block => context.ParseBlock(region.BodyRelativeSpan),
            _ => throw new InvalidOperationException($"Unsupported macro fragment kind '{region.Kind}'.")
        };

    internal static IEnumerable<CompletionItem> GetBasicKeywordCompletions(SyntaxToken token, int position)
    {
        var prefix = token.IsKind(SyntaxKind.IdentifierToken)
            ? token.ValueText
            : token.Parent is IdentifierNameSyntax { Identifier.IsMissing: false } identifierName
                ? identifierName.Identifier.ValueText
                : string.Empty;

        var replacementSpan = token.IsKind(SyntaxKind.IdentifierToken)
            ? token.Span
            : token.Parent is IdentifierNameSyntax { Identifier.IsMissing: false } identifier
                ? identifier.Identifier.Span
                : new TextSpan(position, 0);

        return BasicKeywords
            .Where(k => string.IsNullOrEmpty(prefix) || k.StartsWith(prefix, StringComparison.OrdinalIgnoreCase))
            .Select(keyword => new CompletionItem(
                DisplayText: keyword,
                InsertionText: keyword,
                ReplacementSpan: replacementSpan));
    }
}
