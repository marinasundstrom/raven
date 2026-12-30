using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class ConvertIfElseToMatchRefactoringProvider : CodeRefactoringProvider
{
    public override void RegisterRefactorings(CodeRefactoringContext context)
    {
        if (!RefactoringSelectionHelper.TryGetSelectedNode(context, out _, out _, out var node))
            return;

        SyntaxNode? statement = node;
        while (statement is not null and not (IfStatementSyntax or IfPatternStatementSyntax))
            statement = statement.Parent;
        if (statement is null || !RefactoringSelectionHelper.IntersectsSelection(context, statement.Span))
            return;

        var sourceText = context.Document.GetTextAsync(context.CancellationToken).GetAwaiter().GetResult();
        string expressionText;
        string patternText;
        StatementSyntax thenStatement;
        StatementSyntax elseStatement;

        if (statement is IfPatternStatementSyntax ifPatternStatement)
        {
            if (ifPatternStatement.ElseClause is null)
                return;

            expressionText = sourceText.GetSubText(ifPatternStatement.Expression.Span);
            var rawPatternText = sourceText.GetSubText(ifPatternStatement.Pattern.Span);
            patternText = ifPatternStatement.BindingKeyword.Kind == SyntaxKind.None
                ? rawPatternText
                : $"{ifPatternStatement.BindingKeyword.Text} {rawPatternText}";
            thenStatement = ifPatternStatement.ThenStatement;
            elseStatement = ifPatternStatement.ElseClause.Statement;
        }
        else
        {
            if (statement is not IfStatementSyntax ifStatement ||
                ifStatement.ElseClause is null ||
                ifStatement.Condition is not IsPatternExpressionSyntax isPattern)
            {
                return;
            }

            expressionText = sourceText.GetSubText(isPattern.Expression.Span);
            patternText = sourceText.GetSubText(isPattern.Pattern.Span);
            thenStatement = ifStatement.ThenStatement;
            elseStatement = ifStatement.ElseClause.Statement;
        }

        var indent = GetIndentation(sourceText, statement.Span.Start);
        var thenText = IndentStatementText(sourceText.GetSubText(thenStatement.Span), indent);
        var elseText = IndentStatementText(sourceText.GetSubText(elseStatement.Span), indent);

        var firstLf = sourceText.ToString().IndexOf('\n');
        var newLine = firstLf > 0 && sourceText[firstLf - 1] == '\r' ? "\r\n" : "\n";
        var replacement =
            $"match {expressionText} {{{newLine}" +
            $"{indent}    {patternText} => {thenText}{newLine}" +
            $"{indent}    _ => {elseText}{newLine}" +
            $"{indent}}}{newLine}";

        context.RegisterRefactoring(
            CodeAction.CreateTextChange(
                "Convert if/else to match",
                context.Document.Id,
                new TextChange(statement.Span, replacement)));
    }

    private static string GetIndentation(SourceText sourceText, int position)
    {
        var lineStart = position;
        while (lineStart > 0)
        {
            var previous = sourceText[lineStart - 1];
            if (previous is '\n' or '\r')
                break;

            lineStart--;
        }

        var indentEnd = lineStart;
        while (indentEnd < sourceText.Length)
        {
            var current = sourceText[indentEnd];
            if (current is not (' ' or '\t'))
                break;

            indentEnd++;
        }

        return sourceText.GetSubText(lineStart, indentEnd - lineStart);
    }

    private static string IndentStatementText(string statementText, string indent)
    {
        var newLine = statementText.Contains("\r\n", StringComparison.Ordinal) ? "\r\n" : "\n";
        return statementText.Replace(newLine, $"{newLine}{indent}", StringComparison.Ordinal);
    }

}
