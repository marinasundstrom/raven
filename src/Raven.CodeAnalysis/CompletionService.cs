using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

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

    /// <summary>
    /// Gets the completion items available at the specified position.
    /// </summary>
    /// <param name="compilation">The compilation that contains the syntax tree.</param>
    /// <param name="syntaxTree">The syntax tree being queried.</param>
    /// <param name="position">The position within the syntax tree.</param>
    /// <returns>A sequence of completion items applicable at the position.</returns>
    public IEnumerable<CompletionItem> GetCompletions(Compilation compilation, SyntaxTree syntaxTree, int position)
    {
        var site = CompletionSite.Create(syntaxTree, position);
        try
        {
            return GetCompletions(site, compilation.GetSemanticModel(syntaxTree), CancellationToken.None);
        }
        catch
        {
            return site.GetFallback();
        }
    }

    public IEnumerable<CompletionItem> GetCompletions(SemanticModel semanticModel, int position)
    {
        var site = CompletionSite.Create(semanticModel.SyntaxTree, position);
        try
        {
            return GetCompletions(site, semanticModel, CancellationToken.None);
        }
        catch
        {
            return site.GetFallback();
        }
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
        var start = Stopwatch.GetTimestamp();
        if (!ImportCompletion.TryGet(compilation, syntaxTree, position, out var items))
        {
            completion = default;
            return false;
        }

        completion = new CompletionComputation(items, 0, Stopwatch.GetElapsedTime(start).TotalMilliseconds, false, null);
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
        var start = Stopwatch.GetTimestamp();
        SemanticModel model;
        try
        {
            model = compilation.GetSemanticModel(syntaxTree);
        }
        catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
        {
            throw;
        }
        catch (Exception ex)
        {
            cancellationToken.ThrowIfCancellationRequested();
            var elapsed = Stopwatch.GetElapsedTime(start).TotalMilliseconds;
            var fallbackStart = Stopwatch.GetTimestamp();
            var items = CompletionSite.Create(syntaxTree, position).GetFallback();
            return new CompletionComputation(items, elapsed, Stopwatch.GetElapsedTime(fallbackStart).TotalMilliseconds,
                UsedFallback: true, ex.GetType().Name);
        }

        return GetCompletionsWithMetrics(model, position, cancellationToken, Stopwatch.GetElapsedTime(start).TotalMilliseconds);
    }

    internal CompletionComputation GetCompletionsWithMetrics(SemanticModel semanticModel, int position)
        => GetCompletionsWithMetrics(semanticModel, position, CancellationToken.None);

    private CompletionComputation GetCompletionsWithMetrics(
        SemanticModel semanticModel,
        int position,
        CancellationToken cancellationToken,
        double semanticModelMs = 0)
    {
        cancellationToken.ThrowIfCancellationRequested();
        var site = CompletionSite.Create(semanticModel.SyntaxTree, position);
        var start = Stopwatch.GetTimestamp();
        try
        {
            var items = GetCompletions(site, semanticModel, cancellationToken).ToImmutableArray();
            return new CompletionComputation(items, semanticModelMs, Stopwatch.GetElapsedTime(start).TotalMilliseconds,
                UsedFallback: false, FailureType: null);
        }
        catch (OperationCanceledException) when (cancellationToken.IsCancellationRequested)
        {
            throw;
        }
        catch (Exception ex)
        {
            cancellationToken.ThrowIfCancellationRequested();
            var items = site.GetFallback();
            return new CompletionComputation(items, semanticModelMs, Stopwatch.GetElapsedTime(start).TotalMilliseconds,
                UsedFallback: true, ex.GetType().Name);
        }
    }

    private static IEnumerable<CompletionItem> GetCompletions(
        CompletionSite site,
        SemanticModel semanticModel,
        CancellationToken cancellationToken)
    {
        var position = site.Position;
        var hasMacroFragment = MacroFragmentCompletion.TryGetToken(
            site.Token,
            semanticModel,
            position,
            cancellationToken,
            out var fragmentToken,
            out var invocation,
            out var resolutionContext,
            out var fragmentLocals);
        if (hasMacroFragment)
        {
            if (site.IsNonCode)
                return [];
            return CompletionProvider.GetCompletionsForMacroFragment(
                fragmentToken,
                semanticModel,
                invocation!,
                fragmentLocals,
                position,
                site.ForceInsertionAtCaret || fragmentToken.Kind == SyntaxKind.None);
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

        return site.IsNonCode ? [] : CompletionProvider.GetCompletions(site, semanticModel);
    }
}
