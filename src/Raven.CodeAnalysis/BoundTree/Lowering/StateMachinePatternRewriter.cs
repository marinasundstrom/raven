using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

// Generated visitors dispatch the pattern kinds and rewrite logical patterns.
// These nodes also carry expressions that must use the machine's storage.
internal abstract class StateMachinePatternRewriter : BoundTreeRewriter
{
    private BoundPattern RewritePattern(BoundPattern pattern) => (BoundPattern)VisitPattern(pattern);

    private BoundExpression RewriteValue(BoundExpression expression) => VisitExpression(expression) ?? expression;

    public override BoundNode VisitIsPatternExpression(BoundIsPatternExpression node) =>
        node.Update(RewriteValue(node.Expression), RewritePattern(node.Pattern), node.BooleanType, node.Reason);

    public override BoundNode VisitMatchStatement(BoundMatchStatement node) =>
        node.Update(RewriteValue(node.Expression), RewriteArms(node.Arms));

    public override BoundNode VisitMatchExpression(BoundMatchExpression node) =>
        node.Update(RewriteValue(node.Expression), RewriteArms(node.Arms), node.Type!);

    public override BoundNode VisitMatchArm(BoundMatchArm node)
    {
        var pattern = RewritePattern(node.Pattern);
        var guard = VisitExpression(node.Guard) ?? node.Guard;
        var expression = RewriteValue(node.Expression);
        return ReferenceEquals(pattern, node.Pattern) && ReferenceEquals(guard, node.Guard) && ReferenceEquals(expression, node.Expression)
            ? node
            : new BoundMatchArm(pattern, guard, expression);
    }

    private ImmutableArray<BoundMatchArm> RewriteArms(ImmutableArray<BoundMatchArm> arms)
    {
        ImmutableArray<BoundMatchArm>.Builder? changes = null;
        for (var i = 0; i < arms.Length; i++)
        {
            var arm = (BoundMatchArm)VisitMatchArm(arms[i]);
            if (!ReferenceEquals(arm, arms[i]))
                (changes ??= arms.ToBuilder())[i] = arm;
        }
        return changes?.MoveToImmutable() ?? arms;
    }

    private ImmutableArray<BoundPattern> RewritePatterns(ImmutableArray<BoundPattern> patterns)
    {
        ImmutableArray<BoundPattern>.Builder? changes = null;
        for (var i = 0; i < patterns.Length; i++)
        {
            var pattern = RewritePattern(patterns[i]);
            if (!ReferenceEquals(pattern, patterns[i]))
                (changes ??= patterns.ToBuilder())[i] = pattern;
        }
        return changes?.MoveToImmutable() ?? patterns;
    }

    public override BoundNode VisitGuardedPattern(BoundGuardedPattern node)
    {
        var inner = RewritePattern(node.Pattern);
        var guard = node.GuardPattern is { } pattern ? RewritePattern(pattern) : null;
        var expression = VisitExpression(node.GuardExpression) ?? node.GuardExpression;
        return ReferenceEquals(inner, node.Pattern) && ReferenceEquals(guard, node.GuardPattern) && ReferenceEquals(expression, node.GuardExpression)
            ? node
            : new BoundGuardedPattern(inner, guard, expression, node.Reason);
    }

    public override BoundNode VisitCasePattern(BoundCasePattern node)
    {
        var arguments = RewritePatterns(node.Arguments);
        return arguments == node.Arguments ? node :
            new BoundCasePattern(node.CaseSymbol, node.TryGetMethod, arguments, node.Designator, node.Reason);
    }

    public override BoundNode VisitUnionMemberPattern(BoundUnionMemberPattern node)
    {
        var inner = RewritePattern(node.Pattern);
        return ReferenceEquals(inner, node.Pattern) ? node :
            new BoundUnionMemberPattern(node.UnionType, node.MemberType, node.TryGetMethod, inner, node.Reason);
    }

    public override BoundNode VisitPositionalPattern(BoundPositionalPattern node)
    {
        var elements = RewritePatterns(node.Elements);
        return elements == node.Elements ? node :
            new BoundPositionalPattern(node.Type, elements, node.Designator, node.Reason,
                node.RestIndex, node.ElementWidths, node.ElementKinds, node.IsSequence);
    }

    public override BoundNode VisitDeconstructPattern(BoundDeconstructPattern node)
    {
        var arguments = RewritePatterns(node.Arguments);
        return arguments == node.Arguments ? node :
            new BoundDeconstructPattern(node.InputType, node.ReceiverType, node.NarrowedType,
                node.DeconstructMethod, arguments, node.Designator, node.Reason);
    }

    public override BoundNode VisitConstantPattern(BoundConstantPattern node)
    {
        if (node.Expression is not { } expression)
            return node;

        var value = RewriteValue(expression);
        return ReferenceEquals(value, expression) ? node : new BoundConstantPattern(value, node.Designator, node.Reason);
    }

    public override BoundNode VisitPropertyPattern(BoundPropertyPattern node)
    {
        var items = node.Properties;
        ImmutableArray<BoundPropertySubpattern>.Builder? changes = null;
        for (var i = 0; i < items.Length; i++)
        {
            var item = items[i];
            var pattern = RewritePattern(item.Pattern);
            if (!ReferenceEquals(pattern, item.Pattern))
                (changes ??= items.ToBuilder())[i] = item with { Pattern = pattern };
        }
        return changes is null ? node :
            new BoundPropertyPattern(node.InputType, node.ReceiverType, node.NarrowedType,
                node.Designator, changes.MoveToImmutable(), node.Reason);
    }

    public override BoundNode VisitDictionaryPattern(BoundDictionaryPattern node)
    {
        var items = node.Entries;
        ImmutableArray<BoundDictionarySubpattern>.Builder? changes = null;
        for (var i = 0; i < items.Length; i++)
        {
            var item = items[i];
            var key = RewriteValue(item.Key);
            var pattern = RewritePattern(item.Pattern);
            if (!ReferenceEquals(key, item.Key) || !ReferenceEquals(pattern, item.Pattern))
                (changes ??= items.ToBuilder())[i] = new BoundDictionarySubpattern(key, pattern);
        }
        return changes is null ? node :
            new BoundDictionaryPattern(node.InputType, node.ReceiverType, node.KeyType, node.ValueType,
                node.Designator, changes.MoveToImmutable(), node.Reason);
    }

    public override BoundNode VisitComparisonPattern(BoundComparisonPattern node)
    {
        var value = RewriteValue(node.Value);
        return ReferenceEquals(value, node.Value) ? node :
            new BoundComparisonPattern(node.InputType, node.Operator, value, node.Reason);
    }

    public override BoundNode VisitRangePattern(BoundRangePattern node)
    {
        var lower = VisitExpression(node.LowerBound) ?? node.LowerBound;
        var upper = VisitExpression(node.UpperBound) ?? node.UpperBound;
        return ReferenceEquals(lower, node.LowerBound) && ReferenceEquals(upper, node.UpperBound) ? node :
            new BoundRangePattern(node.Type, lower, upper, node.IsUpperExclusive, node.Reason);
    }
}
