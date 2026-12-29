using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Workspace
{
    /// <summary>
    /// Gets code fixes for project diagnostics produced by the supplied providers.
    /// </summary>
    public ImmutableArray<CodeFix> GetCodeFixes(
        ProjectId projectId,
        IEnumerable<CodeFixProvider> providers,
        CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(providers);
        var project = GetDiagnosticProject(projectId, cancellationToken);
        var compilation = GetCompilation(project, new HashSet<ProjectId>(), _analysisProjectCompilations);
        var diagnostics = GetDiagnostics(project, compilation, analyzerOptions, cancellationToken);
        return CollectCodeFixes(project, providers, diagnostics, cancellationToken);
    }

    /// <summary>
    /// Gets code fixes for an existing diagnostic set without recomputing project diagnostics.
    /// </summary>
    public ImmutableArray<CodeFix> GetCodeFixes(
        ProjectId projectId,
        IEnumerable<CodeFixProvider> providers,
        IEnumerable<Diagnostic> diagnostics,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(providers);
        ArgumentNullException.ThrowIfNull(diagnostics);
        var project = GetDiagnosticProject(projectId, cancellationToken);
        return CollectCodeFixes(project, providers, diagnostics.ToImmutableArray(), cancellationToken);
    }

    private static ImmutableArray<CodeFix> CollectCodeFixes(Project project, IEnumerable<CodeFixProvider> providers,
        ImmutableArray<Diagnostic> diagnostics, CancellationToken cancellationToken)
    {
        if (diagnostics.IsEmpty)
            return [];

        var providerMap = new Dictionary<string, List<CodeFixProvider>>(StringComparer.OrdinalIgnoreCase);
        var wildcardProviders = new List<CodeFixProvider>();
        var extensions = project.AnalyzerReferences.SelectMany(static reference => reference.Extensions?.Create<CodeFixProvider>() ?? []);
        foreach (var provider in providers.Concat(extensions))
        {
            cancellationToken.ThrowIfCancellationRequested();
            foreach (var id in provider.FixableDiagnosticIds)
            {
                if (string.Equals(id, "*", StringComparison.Ordinal))
                {
                    wildcardProviders.Add(provider);
                    continue;
                }

                if (!providerMap.TryGetValue(id, out var list))
                {
                    list = [];
                    providerMap.Add(id, list);
                }

                list.Add(provider);
            }
        }

        if (providerMap.Count == 0 && wildcardProviders.Count == 0)
            return [];

        using var documents = new DiagnosticDocumentLookup(project);
        var fixes = ImmutableArray.CreateBuilder<CodeFix>();
        var seenProviders = new HashSet<CodeFixProvider>();
        foreach (var diagnostic in diagnostics)
        {
            cancellationToken.ThrowIfCancellationRequested();
            seenProviders.Clear();
            if (providerMap.TryGetValue(diagnostic.Id, out var specificProviders))
                seenProviders.UnionWith(specificProviders);
            seenProviders.UnionWith(wildcardProviders);
            if (seenProviders.Count == 0 || documents.Find(diagnostic, cancellationToken) is not { } document)
                continue;

            foreach (var provider in seenProviders)
            {
                cancellationToken.ThrowIfCancellationRequested();
                var actionBucket = new List<CodeAction>();
                var context = new CodeFixContext(
                    document,
                    diagnostic,
                    diagnostics,
                    actionBucket.Add,
                    cancellationToken);

                provider.RegisterCodeFixes(context);

                foreach (var action in actionBucket)
                    fixes.Add(new CodeFix(document.Id, diagnostic, action, provider));
            }
        }

        cancellationToken.ThrowIfCancellationRequested();
        return fixes
            .OrderBy(x => x.Diagnostic.Location)
            .ThenBy(x => x.Action.Title, StringComparer.Ordinal)
            .ToImmutableArray();
    }

    /// <summary>Gets a Fix All action for equivalent fixes within the requested scope.</summary>
    public CodeAction? GetFixAll(
        ProjectId projectId,
        CodeFixProvider provider,
        FixAllScope scope,
        string codeActionEquivalenceKey,
        DocumentId? documentId = null,
        CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default)
    {
        if (provider is null)
            throw new ArgumentNullException(nameof(provider));
        if (string.IsNullOrWhiteSpace(codeActionEquivalenceKey))
            throw new ArgumentException("A Fix All action requires a non-empty equivalence key.", nameof(codeActionEquivalenceKey));

        var project = GetDiagnosticProject(projectId, cancellationToken);
        var solution = project.Solution;
        var document = documentId is { } requestedDocumentId
            ? solution.GetDocument(requestedDocumentId)
            : null;
        if (scope == FixAllScope.Document && (document is null || document.Project.Id != projectId))
            throw new ArgumentException("Document scope requires a document in the requested project.", nameof(documentId));

        var fixAllProvider = provider.GetFixAllProvider();
        if (fixAllProvider is null || !fixAllProvider.GetSupportedFixAllScopes().Contains(scope))
            return null;

        var supportedIds = fixAllProvider
            .GetSupportedFixAllDiagnosticIds(provider)
            .ToImmutableHashSet(StringComparer.OrdinalIgnoreCase);
        var supportsAllIds = supportedIds.Contains("*");
        var groups = new Dictionary<DocumentId, List<Diagnostic>>();
        var projects = scope == FixAllScope.Solution ? solution.Projects : [project];

        foreach (var candidateProject in projects)
        {
            cancellationToken.ThrowIfCancellationRequested();
            var compilation = GetCompilation(candidateProject, new HashSet<ProjectId>(), _analysisProjectCompilations);
            var diagnostics = GetDiagnostics(candidateProject, compilation, analyzerOptions, cancellationToken);
            using var documents = new DiagnosticDocumentLookup(candidateProject);
            foreach (var diagnostic in diagnostics)
            {
                cancellationToken.ThrowIfCancellationRequested();
                if (!supportsAllIds && !supportedIds.Contains(diagnostic.Id))
                    continue;
                if (documents.Find(diagnostic, cancellationToken) is not { } owner)
                    continue;
                if (scope == FixAllScope.Document && owner.Id != documentId)
                    continue;

                if (!groups.TryGetValue(owner.Id, out var group))
                {
                    group = [];
                    groups.Add(owner.Id, group);
                }
                group.Add(diagnostic);
            }
        }

        if (groups.Count == 0)
            return null;

        var entries = groups.ToImmutableDictionary(static pair => pair.Key, static pair => pair.Value.ToImmutableArray());
        return fixAllProvider.GetFixAsync(new FixAllContext(
                solution,
                project,
                document,
                provider,
                scope,
                codeActionEquivalenceKey,
                entries,
                cancellationToken))
            .GetAwaiter()
            .GetResult();
    }

    /// <summary>
    /// Applies code fixes one-at-a-time, reanalyzing between each application.
    /// </summary>
    public ApplyCodeFixesResult ApplyCodeFixes(
        ProjectId projectId,
        IEnumerable<CodeFixProvider> providers,
        Func<CodeFix, bool>? predicate = null,
        int maxIterations = 100,
        CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default)
    {
        if (providers is null)
            throw new ArgumentNullException(nameof(providers));
        if (maxIterations < 1)
            throw new ArgumentOutOfRangeException(nameof(maxIterations));

        var solution = CurrentSolution;
        var applied = ImmutableArray.CreateBuilder<CodeFix>();
        while (applied.Count < maxIterations)
        {
            var fixes = GetCodeFixes(projectId, providers, analyzerOptions, cancellationToken);
            var selected = predicate is null ? fixes.FirstOrDefault() : fixes.FirstOrDefault(predicate);
            if (selected is null)
                break;

            var updated = selected.Action.GetChangedSolution(solution, cancellationToken);
            cancellationToken.ThrowIfCancellationRequested();
            if (updated.Version == solution.Version)
                break;

            TryApplyChanges(updated);
            solution = updated;
            applied.Add(selected);
        }

        return new ApplyCodeFixesResult(solution, applied.Count, applied.ToImmutable());
    }

    // Index trees only as far as needed. Resolve external paths only after an identity miss.
    private sealed class DiagnosticDocumentLookup(Project project) : IDisposable
    {
        private readonly IEnumerator<Document> _remaining = project.Documents.GetEnumerator();
        private readonly Dictionary<SyntaxTree, Document> _trees = new(ReferenceEqualityComparer.Instance);
        private Dictionary<string, Document>? _paths;

        public Document? Find(Diagnostic diagnostic, CancellationToken cancellationToken)
        {
            if (diagnostic.Location.SourceTree is { } source)
            {
                if (_trees.TryGetValue(source, out var found))
                    return found;

                while (_remaining.MoveNext())
                {
                    cancellationToken.ThrowIfCancellationRequested();
                    var candidate = _remaining.Current;
                    if (candidate.SyntaxTree is not { } tree)
                        continue;
                    _trees.TryAdd(tree, candidate);
                    if (ReferenceEquals(tree, source))
                        return candidate;
                }
            }

            var path = diagnostic.Location.GetLineSpan().Path;
            if (string.IsNullOrWhiteSpace(path))
                return null;

            if (_paths is null)
            {
                _paths = new(StringComparer.OrdinalIgnoreCase);
                foreach (var candidate in project.Documents)
                {
                    cancellationToken.ThrowIfCancellationRequested();
                    if (!string.IsNullOrWhiteSpace(candidate.FilePath))
                        _paths.TryAdd(Path.GetFullPath(candidate.FilePath), candidate);
                }
            }
            return _paths.GetValueOrDefault(Path.GetFullPath(path));
        }

        public void Dispose() => _remaining.Dispose();
    }
}
