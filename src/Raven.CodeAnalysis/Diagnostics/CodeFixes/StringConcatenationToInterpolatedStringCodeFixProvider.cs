using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class StringConcatenationToInterpolatedStringCodeFixProvider : CodeFixProvider
{
    private const string EquivalenceKey = nameof(StringConcatenationToInterpolatedStringCodeFixProvider);
    private static readonly ImmutableArray<string> FixableIds =
        [StringConcatenationAnalyzer.DiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!string.Equals(diagnostic.Id, StringConcatenationAnalyzer.DiagnosticId, StringComparison.OrdinalIgnoreCase))
            return;

        if (!diagnostic.Location.IsInSource)
            return;

        var root = context.Document.SyntaxTree?.GetRoot(context.CancellationToken);
        if (root?.FindNode(diagnostic.Location.SourceSpan) is not { } node)
            return;

        if (StringConcatenationEdit.Create(context.Document, node, context.CancellationToken,
            StringConcatenationAnalyzer.DiagnosticId, EquivalenceKey) is { } action)
            context.RegisterCodeFix(action);
    }
}
