using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class BoundIndexExpression : BoundExpression
{
    public BoundIndexExpression(BoundExpression value, bool isFromEnd, TypeSymbol type)
        : base(type, null, BoundExpressionReason.None)
    {
        Value = value;
        IsFromEnd = isFromEnd;
    }

    public override TypeSymbol Type => base.Type ?? throw new System.InvalidOperationException("A bound index must have a type.");

    public BoundExpression Value { get; }

    public bool IsFromEnd { get; }
}
