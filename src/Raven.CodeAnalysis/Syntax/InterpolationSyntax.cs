namespace Raven.CodeAnalysis.Syntax;

public sealed partial class InterpolationSyntax
{
    public InterpolationSyntax(SyntaxToken dollarToken, SyntaxToken openBraceToken, ExpressionSyntax expression,
        SyntaxToken closeBraceToken)
        : this(dollarToken, openBraceToken, expression, SyntaxFactory.Token(SyntaxKind.None), null,
            SyntaxFactory.Token(SyntaxKind.None), closeBraceToken)
    {
    }

    public InterpolationSyntax Update(SyntaxToken dollarToken, SyntaxToken openBraceToken, ExpressionSyntax expression,
        SyntaxToken closeBraceToken) =>
        Update(dollarToken, openBraceToken, expression, CommaToken, AlignmentExpression, FormatClauseToken, closeBraceToken);
}

public static partial class SyntaxFactory
{
    public static InterpolationSyntax Interpolation(SyntaxToken dollarToken, SyntaxToken openBraceToken,
        ExpressionSyntax expression, SyntaxToken closeBraceToken) =>
        new(dollarToken, openBraceToken, expression, closeBraceToken);
}
