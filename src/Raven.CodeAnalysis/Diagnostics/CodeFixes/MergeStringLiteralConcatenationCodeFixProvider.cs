using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class MergeStringLiteralConcatenationCodeFixProvider : CodeFixProvider
{
    private const string EquivalenceKey = nameof(MergeStringLiteralConcatenationCodeFixProvider);
    private static readonly ImmutableArray<string> FixableIds =
        [StringConcatenationAnalyzer.MergeDiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!string.Equals(diagnostic.Id, StringConcatenationAnalyzer.MergeDiagnosticId, StringComparison.OrdinalIgnoreCase))
            return;

        if (!diagnostic.Location.IsInSource)
            return;

        var root = context.Document.SyntaxTree?.GetRoot(context.CancellationToken);
        if (root?.FindNode(diagnostic.Location.SourceSpan) is not { } node)
            return;

        if (StringConcatenationEdit.Create(context.Document, node, context.CancellationToken,
            StringConcatenationAnalyzer.MergeDiagnosticId, EquivalenceKey) is { } action)
            context.RegisterCodeFix(action);
    }
}
