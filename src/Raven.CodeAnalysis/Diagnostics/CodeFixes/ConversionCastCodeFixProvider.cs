using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class ConversionCastCodeFixProvider : CodeFixProvider
{
    private const string AddCastEquivalenceKey = nameof(ConversionCastCodeFixProvider) + ".AddCast";
    private const string RemoveCastEquivalenceKey = nameof(ConversionCastCodeFixProvider) + ".RemoveCast";

    private static readonly ImmutableArray<string> FixableIds =
    [
        CompilerDiagnostics.ExplicitConversionExists.Id,
        CompilerDiagnostics.RedundantExplicitCast.Id
    ];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!diagnostic.Location.IsInSource)
            return;

        var root = context.Document.SyntaxTree?.GetRoot(context.CancellationToken);
        var span = diagnostic.Location.SourceSpan;
        var expression = root?.FindNode(span)?.FirstAncestorOrSelf<ExpressionSyntax>();
        if (expression is null || expression.Span != span)
            return;

        if (string.Equals(diagnostic.Id, CompilerDiagnostics.ExplicitConversionExists.Id, StringComparison.OrdinalIgnoreCase))
            RegisterAddExplicitCastFix(context, expression);
        else if (string.Equals(diagnostic.Id, CompilerDiagnostics.RedundantExplicitCast.Id, StringComparison.OrdinalIgnoreCase)
            && expression is CastExpressionSyntax cast)
            RegisterRemoveRedundantCastFix(context, cast);
    }

    private static void RegisterAddExplicitCastFix(CodeFixContext context, ExpressionSyntax expression)
    {
        var args = context.Diagnostic.GetMessageArgs();
        if (args.Length < 2 || expression is CastExpressionSyntax || args[1] is not string targetType || string.IsNullOrWhiteSpace(targetType))
            return;

        var span = expression.Span;
        var prefix = $"({targetType})";
        var change = expression is IdentifierNameSyntax or LiteralExpressionSyntax or ParenthesizedExpressionSyntax or
            InvocationExpressionSyntax or MemberAccessExpressionSyntax or ElementAccessExpressionSyntax
            ? new TextChange(new TextSpan(span.Start, 0), prefix)
            : new TextChange(span, prefix + "(" + context.Document.Text.GetSubText(span) + ")");
        context.RegisterCodeFix(CodeAction.CreateTextChange(
            $"Add explicit cast to '{targetType}'", context.Document.Id, change, $"{AddCastEquivalenceKey}:{targetType}"));
    }

    private static void RegisterRemoveRedundantCastFix(CodeFixContext context, CastExpressionSyntax cast)
    {
        var text = context.Document.Text;
        var start = cast.Span.Start;
        var end = cast.CloseParenToken.Span.End;
        for (var i = start; i < end; i++)
        {
            if (text[i] is '/' or '#')
                return;
        }
        while (end < text.Length && text[end] is ' ' or '\t')
            end++;

        context.RegisterCodeFix(CodeAction.CreateTextChange(
            "Remove redundant explicit cast", context.Document.Id,
            new TextChange(TextSpan.FromBounds(start, end), string.Empty), RemoveCastEquivalenceKey));
    }
}
