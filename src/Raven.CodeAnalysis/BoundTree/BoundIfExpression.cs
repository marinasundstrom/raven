using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class BoundIfExpression : BoundExpression
{
    public BoundExpression Condition { get; }
    public BoundExpression ThenBranch { get; }
    public BoundExpression? ElseBranch { get; }

    public BoundIfExpression(BoundExpression condition, BoundExpression thenBranch, BoundExpression? elseBranch = null)
        : base(Handle(thenBranch, elseBranch), null, BoundExpressionReason.None)
    {
        Condition = condition;
        ThenBranch = thenBranch;
        ElseBranch = elseBranch;
    }

    private static TypeSymbol Handle(BoundExpression thenBranch, BoundExpression? elseBranch)
    {
        var thenType = thenBranch.Type;
        var elseType = elseBranch?.Type;

        if (thenType is null)
            return elseType ?? throw new InvalidOperationException("If expression must have a type.");

        if (elseType is null || SymbolEqualityComparer.Default.Equals(elseType, thenType))
            return thenType;

        var exitsThen = BoundNodeFacts.IsAbruptExpression(thenBranch);
        if (exitsThen != BoundNodeFacts.IsAbruptExpression(elseBranch))
            return exitsThen ? elseType : thenType;

        return TypeSymbolNormalization.GetBestCommonType(new[] { thenType, elseType });
    }
}
