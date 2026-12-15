using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface DiagnosticSetupServices
{
    Diagnostic? GetSetupDiagnostic();
    ImmutableArray<Diagnostic> MacroPartitionDiagnostics { get; }
}

internal interface DocumentDiagnosticServices : DiagnosticSetupServices
{
    IImmutableList<Diagnostic> GetSemanticDiagnostics(SyntaxTree tree, CancellationToken cancellationToken);
}

public partial class Compilation : DocumentDiagnosticServices
{
    Diagnostic? DiagnosticSetupServices.GetSetupDiagnostic() =>
        GetSetupDiagnostic(BootstrapCompilationServices.Instance);

    ImmutableArray<Diagnostic> DiagnosticSetupServices.MacroPartitionDiagnostics => MacroPartitionDiagnostics;

    IImmutableList<Diagnostic> DocumentDiagnosticServices.GetSemanticDiagnostics(SyntaxTree tree, CancellationToken cancellationToken) =>
        GetSemanticModel(tree).GetDocumentDiagnostics(cancellationToken);

    internal ImmutableArray<Diagnostic> GetDocumentDiagnostics(
        SyntaxTree syntaxTree,
        CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default) =>
        CollectDocumentDiagnostics(this, syntaxTree, analyzerOptions, cancellationToken);

    internal ImmutableArray<Diagnostic> CollectDocumentDiagnostics(
        DocumentDiagnosticServices services,
        SyntaxTree syntaxTree,
        CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);
        cancellationToken.ThrowIfCancellationRequested();
        if (services.GetSetupDiagnostic() is { } failure)
            return [failure];

        var trees = GetDocumentSemanticTrees(syntaxTree);
        if (trees.IsEmpty)
            throw new ArgumentException("Syntax tree is not part of compilation", nameof(syntaxTree));

        var reportSuppressed = analyzerOptions?.ReportSuppressedDiagnostics ?? false;
        var diagnostics = new List<Diagnostic>();
        foreach (var diagnostic in syntaxTree.GetDiagnostics(cancellationToken))
            Add(diagnostic);

        foreach (var tree in trees)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (MacroSyntaxTrees.Contains(tree))
            {
                foreach (var diagnostic in services.MacroPartitionDiagnostics)
                {
                    cancellationToken.ThrowIfCancellationRequested();
                    if (BelongsToTree(diagnostic, tree))
                        Add(diagnostic);
                }
            }
            else
            {
                foreach (var diagnostic in services.GetSemanticDiagnostics(tree, cancellationToken))
                    Add(diagnostic);
            }
        }

        return diagnostics.OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance).ToImmutableArray();

        void Add(Diagnostic diagnostic)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (ApplyCompilationOptions(diagnostic, reportSuppressed, cancellationToken) is { } mapped)
                diagnostics.Add(mapped);
        }
    }

    private bool BelongsToTree(Diagnostic diagnostic, SyntaxTree syntaxTree)
    {
        var source = diagnostic.Location.SourceTree;
        if (ReferenceEquals(source, syntaxTree))
            return true;

        var path = diagnostic.Location.GetLineSpan().Path;
        if (string.IsNullOrWhiteSpace(path) || !string.Equals(path, syntaxTree.FilePath, StringComparison.OrdinalIgnoreCase))
            return false;

        // A projected location may only have a path. A different owned tree has its own identity.
        return source is null || (!SyntaxTrees.Contains(source) && !MacroSyntaxTrees.Contains(source));
    }

    internal ImmutableArray<SyntaxTree> GetDocumentSemanticTrees(SyntaxTree authoredTree)
    {
        if (SyntaxTrees.Contains(authoredTree) || MacroSyntaxTrees.Contains(authoredTree))
            return [authoredTree];

        // A mixed document has two projections. Equal paths alone cannot identify either one.
        var partition = LocalMacroSyntaxClassifier.Partition(authoredTree);
        var consumer = FindProjection(partition.ConsumerTree, SyntaxTrees);
        var macro = FindProjection(partition.MacroTree, MacroSyntaxTrees);
        if (consumer is null)
            return macro is null ? [] : [macro];

        return macro is null || ReferenceEquals(consumer, macro) ? [consumer] : [consumer, macro];
    }

    private static SyntaxTree? FindProjection(SyntaxTree? projection, SyntaxTree[] candidates)
    {
        if (projection is null)
            return null;

        if (Array.IndexOf(candidates, projection) >= 0)
            return projection;

        var text = projection.GetText();
        SyntaxTree? equivalent = null;
        foreach (var candidate in candidates)
        {
            if (!candidate.GetText().ContentEquals(text))
                continue;

            if (string.Equals(candidate.FilePath, projection.FilePath, StringComparison.OrdinalIgnoreCase))
                return candidate;

            equivalent ??= candidate;
        }
        return equivalent;
    }
}
