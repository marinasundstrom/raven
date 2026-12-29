using System.Collections.Immutable;
using System.Text;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class RemoveRedundantImportCodeFixProvider : CodeFixProvider
{
    private const string EquivalenceKey = nameof(RemoveRedundantImportCodeFixProvider);

    private static readonly ImmutableArray<string> FixableIds =
    [
        CompilerDiagnostics.ImportDirectiveRedundantWithGlobalImport.Id,
        UnusedImportDirectiveAnalyzer.DiagnosticId
    ];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var document = context.Document;
        var root = document.SyntaxTree?.GetRoot(context.CancellationToken);
        if (root is null || FindImport(context.Diagnostic, root) is not { } directive)
            return;

        var span = directive.Span;
        var diagnostics = context.Diagnostics;
        foreach (var other in diagnostics)
        {
            if (ReferenceEquals(other, context.Diagnostic))
                continue;
            if (FindImport(other, root) is { } candidate && candidate.Span != span)
            {
                context.RegisterCodeFix(CodeAction.Create(
                    "Remove all redundant or unused imports",
                    (solution, token) => RemoveAll(solution, document, root, diagnostics, token)));
                break;
            }
        }

        var removal = LineRemoval.GetSpan(document.Text, span);
        context.RegisterCodeFix(CodeAction.CreateTextChange(
            "Remove redundant import", document.Id, new TextChange(removal, string.Empty), EquivalenceKey));
    }

    private static Solution RemoveAll(Solution solution, Document document, SyntaxNode root,
        ImmutableArray<Diagnostic> diagnostics, CancellationToken token)
    {
        var text = document.Text;
        if (!ReferenceEquals(solution.GetDocument(document.Id)?.Text, text))
            return solution;

        var spans = new SortedSet<TextSpan>();
        foreach (var diagnostic in diagnostics)
        {
            token.ThrowIfCancellationRequested();
            if (FindImport(diagnostic, root) is { } directive)
                spans.Add(LineRemoval.GetSpan(text, directive.Span));
        }
        if (spans.Count == 0)
            return solution;

        var source = text.ToString();
        var builder = new StringBuilder();
        var start = spans.Min.Start;
        var position = start;
        foreach (var span in spans)
        {
            if (position < span.Start)
                builder.Append(source, position, span.Start - position);
            position = Math.Max(position, span.End);
        }
        var change = new TextChange(TextSpan.FromBounds(start, position), builder.ToString());
        return solution.WithDocumentText(document.Id, text.WithChange(change));
    }

    private static ImportDirectiveSyntax? FindImport(Diagnostic diagnostic, SyntaxNode root)
    {
        var location = diagnostic.Location;
        if (!location.IsInSource || (!string.Equals(diagnostic.Id, FixableIds[0], StringComparison.OrdinalIgnoreCase) &&
            !string.Equals(diagnostic.Id, FixableIds[1], StringComparison.OrdinalIgnoreCase)))
            return null;

        var tree = root.SyntaxTree;
        if (tree is not null && !ReferenceEquals(location.SourceTree, tree))
        {
            var path = location.GetLineSpan().Path;
            var current = tree.FilePath;
            if (string.IsNullOrWhiteSpace(path) || string.IsNullOrWhiteSpace(current) ||
                !string.Equals(Path.GetFullPath(path), Path.GetFullPath(current), StringComparison.OrdinalIgnoreCase))
                return null;
        }
        var span = location.SourceSpan;
        if (span.End > root.FullSpan.End)
            return null;
        var directive = root.FindToken(span.Start).Parent?.FirstAncestorOrSelf<ImportDirectiveSyntax>();
        if (directive is null)
            return null;
        var bounds = directive.Span;
        return bounds.Start <= span.Start && bounds.End >= span.End ? directive : null;
    }
}
