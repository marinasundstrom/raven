using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class PreferDuLinqExtensionsCodeFixProvider : CodeFixProvider
{
    private static readonly ImmutableArray<string> FixableIds = [PreferDuLinqExtensionsAnalyzer.DiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!string.Equals(diagnostic.Id, PreferDuLinqExtensionsAnalyzer.DiagnosticId, StringComparison.OrdinalIgnoreCase))
            return;

        if (!diagnostic.Location.IsInSource)
            return;

        var args = diagnostic.GetMessageArgs();
        if (args.Length < 1 || args[0] is not string preferredName || string.IsNullOrWhiteSpace(preferredName))
            return;

        var root = context.Document.SyntaxTree?.GetRoot(context.CancellationToken);
        var span = diagnostic.Location.SourceSpan;
        if (root is null || span.End > root.FullSpan.End)
            return;

        var name = root.FindToken(span.Start).Parent?.FirstAncestorOrSelf<SimpleNameSyntax>();
        if (name?.FirstAncestorOrSelf<InvocationExpressionSyntax>() is not { } invocation)
            return;

        var identifier = name.Identifier.Span;
        if (identifier.Start != span.Start || name.Span.End != span.End)
            return;

        if (!preferredName.EndsWith("OrError", StringComparison.Ordinal))
        {
            context.RegisterCodeFix(CodeAction.CreateTextChange(
                $"Replace with '{preferredName}'", context.Document.Id, new TextChange(identifier, preferredName),
                $"{nameof(PreferDuLinqExtensionsCodeFixProvider)}.Rename:{preferredName}"));
            return;
        }

        // Keep the original identifier outside the edit so the parser can reuse it.
        if (preferredName != name.Identifier.ValueText + "OrError")
            return;

        var list = invocation.ArgumentList;
        if (list.CloseParenToken.IsMissing)
            return;

        var end = list.CloseParenToken.Span.Start;
        var arguments = list.Arguments;
        var separator = arguments.Count == 0 ? "" : arguments.SeparatorCount == arguments.Count ? " " : ", ";
        var middle = context.Document.Text.GetSubText(TextSpan.FromBounds(identifier.End, end));
        var replacement = "OrError" + middle + separator + "() => \"TODO: provide error\"";
        context.RegisterCodeFix(CodeAction.CreateTextChange(
            $"Replace with '{preferredName}' and add error placeholder", context.Document.Id,
            new TextChange(TextSpan.FromBounds(identifier.End, end), replacement),
            $"{nameof(PreferDuLinqExtensionsCodeFixProvider)}.Placeholder:{preferredName}"));
    }
}
