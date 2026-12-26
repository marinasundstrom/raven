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
        if (expression is InterpolatedStringExpressionSyntax interpolation)
        {
            foreach (var part in interpolation.Contents)
            {
                if (part is InterpolationSyntax)
                    return interpolation;
            }
        }

        return null;
    }

    public TypeSymbol? Type => Expression.Type;
}
