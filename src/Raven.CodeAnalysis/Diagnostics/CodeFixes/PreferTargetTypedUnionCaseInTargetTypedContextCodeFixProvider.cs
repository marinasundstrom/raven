using System.Collections.Immutable;

using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class PreferTargetTypedUnionCaseInTargetTypedContextCodeFixProvider : CodeFixProvider
{
    private const string EquivalenceKey = nameof(PreferTargetTypedUnionCaseInTargetTypedContextCodeFixProvider);
    private static readonly ImmutableArray<string> FixableIds =
        [PreferTargetTypedUnionCaseInTargetTypedContextAnalyzer.DiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!string.Equals(diagnostic.Id, PreferTargetTypedUnionCaseInTargetTypedContextAnalyzer.DiagnosticId, StringComparison.OrdinalIgnoreCase))
            return;

        if (!diagnostic.Location.IsInSource)
            return;

        if (!SuggestionsDiagnosticProperties.TryGetRewriteSuggestion(diagnostic, out var original, out var rewritten))
            return;

        var span = diagnostic.Location.SourceSpan;
        var text = context.Document.Text;
        if (span.End > text.Length)
            return;

        if (span.Length != original.Length || string.CompareOrdinal(text.ToString(), span.Start, original, 0, span.Length) != 0)
            return;

        var change = new TextChange(span, rewritten);
        context.RegisterCodeFix(
            CodeAction.CreateTextChange(
                "Rewrite to target-typed union case syntax",
                context.Document.Id,
                change,
                EquivalenceKey));
    }
}
