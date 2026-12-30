using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class BoundRangeExpression : BoundExpression
{
    public BoundRangeExpression(
        BoundIndexExpression? left,
        BoundIndexExpression? right,
        TypeSymbol type,
        bool isUpperExclusive = true)
        : base(type, null, BoundExpressionReason.None)
    {
        Left = left;
        Right = right;
        IsUpperExclusive = isUpperExclusive;
    }

    public override TypeSymbol Type => base.Type ?? throw new System.InvalidOperationException("A bound range must have a type.");

    public BoundIndexExpression? Left { get; }

    public BoundIndexExpression? Right { get; }

    public bool IsUpperExclusive { get; }
}
