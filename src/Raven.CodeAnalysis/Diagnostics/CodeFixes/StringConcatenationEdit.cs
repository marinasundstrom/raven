using System.Globalization;
using System.Text;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

internal static class StringConcatenationEdit
{
    internal static CodeAction? Create(Document document, SyntaxNode node, CancellationToken cancellationToken,
        string? diagnosticId, string? key)
    {
        var concat = node.FirstAncestorOrSelf<InfixOperatorExpressionSyntax>();
        if (concat is not { Kind: SyntaxKind.AddExpression })
            return null;

        var model = document.GetSemanticModelAsync(cancellationToken).GetAwaiter().GetResult();
        if (model is null)
            return null;

        if (diagnosticId != StringConcatenationAnalyzer.MergeDiagnosticId)
        {
            while (concat.Parent is InfixOperatorExpressionSyntax { Kind: SyntaxKind.AddExpression } parent &&
                   StringConcatenationAnalyzer.IsStringType(model.GetTypeInfo(parent).Type))
                concat = parent;
        }
        if (!StringConcatenationAnalyzer.IsStringType(model.GetTypeInfo(concat).Type))
            return null;

        var span = concat.Span;
        foreach (var trivia in concat.DescendantTrivia())
        {
            if (trivia.SpanStart >= span.Start && trivia.SpanStart < span.End &&
                trivia.Kind is not (SyntaxKind.WhitespaceTrivia or SyntaxKind.TabTrivia or SyntaxKind.LineFeedTrivia or
                    SyntaxKind.CarriageReturnTrivia or SyntaxKind.CarriageReturnLineFeedTrivia or SyntaxKind.EndOfLineTrivia))
                return null;
        }

        var builder = new StringBuilder();
        builder.Append('"');
        var left = AppendPart(builder, concat.Left, model);
        var right = AppendPart(builder, concat.Right, model);
        var interpolated = left || right;
        if (diagnosticId != null && interpolated != (diagnosticId == StringConcatenationAnalyzer.DiagnosticId))
            return null;

        var title = interpolated ? "Convert to interpolated string" : "Merge string concatenation";
        return CodeAction.CreateTextChange(title, document.Id, new TextChange(span, builder.Append('"').ToString()), key);
    }

    // Return true when this subtree contains an interpolation.
    private static bool AppendPart(StringBuilder builder, ExpressionSyntax part, SemanticModel model)
    {
        if (part is InfixOperatorExpressionSyntax { Kind: SyntaxKind.AddExpression } add &&
            StringConcatenationAnalyzer.IsStringType(model.GetTypeInfo(add).Type))
        {
            var left = AppendPart(builder, add.Left, model);
            var right = AppendPart(builder, add.Right, model);
            return left || right;
        }

        var current = part;
        while (current is ParenthesizedExpressionSyntax parens)
            current = parens.Expression;

        if (current is LiteralExpressionSyntax literal)
        {
            if (literal.Kind == SyntaxKind.StringLiteralExpression)
            {
                AppendText(builder, literal.Token.ValueText);
                return false;
            }
            if (AppendConstant(builder, literal.Token.Value))
                return false;
        }
        else
        {
            var symbol = model.GetSymbolInfo(current).Symbol;
            var appended = (symbol?.UnderlyingSymbol ?? symbol) switch
            {
                LocalSymbol { IsConst: true } local => AppendConstant(builder, local.ConstantValue),
                FieldSymbol { IsConst: true } field => AppendConstant(builder, field.GetConstantValue()),
                _ => false
            };
            if (appended)
                return false;
        }
        builder.Append('$').Append('{').Append(part.ToString()).Append('}');
        return true;
    }

    private static bool AppendConstant(StringBuilder builder, object? value)
    {
        if (value is null)
            return true;
        if (value is string or char or bool or sbyte or byte or short or ushort or int or uint or long or ulong or nint or nuint)
        {
            AppendText(builder, Convert.ToString(value, CultureInfo.InvariantCulture) ?? string.Empty);
            return true;
        }
        return false;
    }

    private static void AppendText(StringBuilder builder, string text)
    {
        foreach (var ch in text)
        {
            switch (ch)
            {
                case '\\' or '"' or '$': builder.Append('\\').Append(ch); break;
                case '\n': builder.Append("\\n"); break;
                case '\r': builder.Append("\\r"); break;
                case '\t': builder.Append("\\t"); break;
                default:
                    if (char.IsControl(ch))
                        builder.Append("\\u").Append(((int)ch).ToString("X4"));
                    else
                        builder.Append(ch);
                    break;
            }
        }
    }
}
