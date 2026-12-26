using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

// NOTE: For potential future use
internal readonly struct BoundArgument
{
    public BoundArgument(BoundExpression expression, RefKind refKind, string? name, SyntaxNode? syntax = null, bool isSpread = false) : this()
    {
        Name = name;
        RefKind = refKind;
        Expression = expression;
        Syntax = syntax;
        IsSpread = isSpread;
    }

    public string? Name { get; }

    // Currently handled by the expression
    public RefKind RefKind { get; }
    public BoundExpression Expression { get; }
    public SyntaxNode? Syntax { get; }
    public bool IsSpread { get; }
    public InterpolatedStringExpressionSyntax? DirectInterpolation => GetDirectInterpolation(Syntax);

    internal static InterpolatedStringExpressionSyntax? GetDirectInterpolation(SyntaxNode? syntax)
    {
        var expression = syntax is ArgumentSyntax argument ? argument.Expression : syntax as ExpressionSyntax;
        while (expression is ParenthesizedExpressionSyntax parenthesized)
            expression = parenthesized.Expression;
        return expression is InterpolatedStringExpressionSyntax interpolation &&
            interpolation.Contents.Any(part => part is InterpolationSyntax) ? interpolation : null;
    }

    public ITypeSymbol Type => Expression.Type;
}
