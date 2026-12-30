using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class ExpressionBodyToBlockBodyCodeFixProvider : CodeFixProvider
{
    private static readonly ImmutableArray<string> FixableIds = [ExpressionBodyToBlockBodyAnalyzer.DiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!string.Equals(diagnostic.Id, ExpressionBodyToBlockBodyAnalyzer.DiagnosticId, StringComparison.OrdinalIgnoreCase) ||
            !diagnostic.Location.IsInSource)
            return;

        var root = context.Document.SyntaxTree?.GetRoot(context.CancellationToken);
        var node = root?.FindNode(diagnostic.Location.SourceSpan, getInnermostNodeForTie: true);
        if (FindDeclaration(node) is { } declaration &&
            CreateAction(context.Document, declaration, context.CancellationToken, nameof(ExpressionBodyToBlockBodyCodeFixProvider)) is { } action)
            context.RegisterCodeFix(action);
    }

    internal static SyntaxNode? FindDeclaration(SyntaxNode? node)
    {
        for (; node is not null; node = node.Parent)
        {
            if (node is MethodDeclarationSyntax or FunctionStatementSyntax or AccessorDeclarationSyntax or
                ConstructorDeclarationSyntax or OperatorDeclarationSyntax or ConversionOperatorDeclarationSyntax)
                return node;
        }
        return null;
    }

    internal static CodeAction? CreateAction(Document document, SyntaxNode declaration, CancellationToken cancellationToken, string? key)
    {
        var (body, terminator) = declaration switch
        {
            MethodDeclarationSyntax method => (method.ExpressionBody, method.TerminatorToken),
            FunctionStatementSyntax function => (function.ExpressionBody, function.TerminatorToken),
            AccessorDeclarationSyntax accessor => (accessor.ExpressionBody, accessor.TerminatorToken),
            ConstructorDeclarationSyntax constructor => (constructor.ExpressionBody, constructor.TerminatorToken),
            OperatorDeclarationSyntax op => (op.ExpressionBody, op.TerminatorToken),
            ConversionOperatorDeclarationSyntax conversion => (conversion.ExpressionBody, conversion.TerminatorToken),
            _ => ((ArrowExpressionClauseSyntax?)null, default(SyntaxToken))
        };
        if (body is null || body.Expression.IsMissing)
            return null;

        var expression = body.Expression.Span;
        var end = terminator.Kind == SyntaxKind.SemicolonToken ? terminator.Span.End : body.Span.End;
        var text = document.Text;
        if (ContainsTriviaMarker(text, body.Span.Start, expression.Start) || ContainsTriviaMarker(text, expression.End, end))
            return null;

        var model = document.GetSemanticModelAsync(cancellationToken).GetAwaiter().GetResult();
        if (model is null)
            return null;

        var needsReturn = declaration switch
        {
            AccessorDeclarationSyntax accessor => accessor.Kind == SyntaxKind.GetAccessorDeclaration,
            ConstructorDeclarationSyntax => false,
            _ => model.GetDeclaredSymbol(declaration) is MethodSymbol { ReturnType.SpecialType: not (SpecialType.System_Void or SpecialType.System_Unit) }
        };
        var start = declaration.Span.Start;
        var line = start;
        while (line > 0 && text[line - 1] is not ('\n' or '\r'))
            line--;
        var indentEnd = line;
        while (indentEnd < start && text[indentEnd] is ' ' or '\t')
            indentEnd++;
        var indent = text.GetSubText(line, indentEnd - line);
        var lf = text.ToString().IndexOf('\n');
        var newline = lf > 0 && text[lf - 1] == '\r' ? "\r\n" : "\n";
        var prefix = needsReturn ? "return " : "";
        var replacement = "{" + newline + indent + "    " + prefix + text.GetSubText(expression) + newline + indent + "}";
        var change = new TextChange(new TextSpan(body.Span.Start, end - body.Span.Start), replacement);
        return CodeAction.CreateTextChange("Convert to block body", document.Id, change, key);
    }

    private static bool ContainsTriviaMarker(SourceText text, int start, int end)
    {
        for (var i = start; i < end; i++)
        {
            if (text[i] is '/' or '#')
                return true;
        }
        return false;
    }
}
