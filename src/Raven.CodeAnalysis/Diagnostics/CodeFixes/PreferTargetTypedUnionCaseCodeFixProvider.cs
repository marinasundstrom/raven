using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class PreferTargetTypedUnionCaseCodeFixProvider : CodeFixProvider
{
    private const string EquivalenceKey = nameof(PreferTargetTypedUnionCaseCodeFixProvider);
    private static readonly ImmutableArray<string> FixableIds = [PreferTargetTypedUnionCaseAnalyzer.DiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!string.Equals(diagnostic.Id, PreferTargetTypedUnionCaseAnalyzer.DiagnosticId, StringComparison.OrdinalIgnoreCase))
            return;

        if (!diagnostic.Location.IsInSource)
            return;

        if (!SuggestionsDiagnosticProperties.TryGetRewriteSuggestion(diagnostic, out var original, out var rewritten))
            return;

        var span = diagnostic.Location.SourceSpan;
        var text = context.Document.Text;
        if (span.End > text.Length)
            return;
        var root = context.Document.SyntaxTree?.GetRoot(context.CancellationToken);
        var declaration = root?.FindToken(span.Start).Parent?.FirstAncestorOrSelf<LocalDeclarationStatementSyntax>();
        if (declaration is null)
            return;
        span = declaration.Span;

        if (span.Length != original.Length || string.CompareOrdinal(text.ToString(), span.Start, original, 0, span.Length) != 0)
            return;

        var change = new TextChange(span, rewritten);
        context.RegisterCodeFix(
            CodeAction.CreateTextChange(
                "Rewrite declaration using target-typed union case construction",
                context.Document.Id,
                change,
                EquivalenceKey));
    }
}
