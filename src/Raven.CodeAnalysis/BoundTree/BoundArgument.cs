using System.Linq;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct BoundArgument(
    BoundExpression Expression,
    RefKind RefKind,
    string? Name,
    SyntaxNode? Syntax = null,
    bool IsSpread = false)
{
    public InterpolatedStringExpressionSyntax? DirectInterpolation => GetDirectInterpolation(Syntax);

    internal static InterpolatedStringExpressionSyntax? GetDirectInterpolation(SyntaxNode? syntax)
    {
        var expression = syntax is ArgumentSyntax argument ? argument.Expression : syntax as ExpressionSyntax;
        while (expression is ParenthesizedExpressionSyntax parenthesized)
            expression = parenthesized.Expression;
        return expression is InterpolatedStringExpressionSyntax interpolation &&
            interpolation.Contents.Any(part => part is InterpolationSyntax) ? interpolation : null;
    }

    public TypeSymbol? Type => Expression.Type;
}
