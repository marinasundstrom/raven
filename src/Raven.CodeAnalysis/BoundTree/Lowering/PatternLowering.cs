using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly struct PatternLowering(BoundTreeRewriter visitor, TypeSymbol nullType)
{
    internal BoundIsPatternExpression RewriteIs(BoundIsPatternExpression node)
    {
        var expression = visitor.VisitExpression(node.Expression) ?? node.Expression;
        var pattern = Rewrite(node.Pattern, expression.Type);
        var booleanType = visitor.VisitSymbol(node.BooleanType) as TypeSymbol ?? node.BooleanType;
        return node.Update(expression, pattern, booleanType, node.Reason);
    }

    internal BoundPattern Rewrite(BoundPattern pattern, TypeSymbol? inputType)
    {
        var normalized = pattern switch
        {
            BoundGuardedPattern guarded => RewriteGuarded(guarded, inputType),
            BoundAndPattern andPattern => RewriteBinary(andPattern, inputType),
            BoundOrPattern orPattern => RewriteBinary(orPattern, inputType),
            BoundNotPattern negated => RewriteNot(negated, inputType),
            BoundUnionMemberPattern member => RewriteMember(member),
            BoundConstantPattern constant => RewriteConstant(constant),
            BoundPropertyPattern property => RewriteProperty(property),
            BoundRangePattern range => RewriteRange(range),
            BoundDeclarationPattern { Type.TypeKind: TypeKind.Null, Designator: BoundDiscardDesignator }
                => NullConstant(pattern.Reason),
            _ => pattern
        };

        // Empty properties and null discards can become union member tests.
        if (inputType is null)
            return normalized;

        return normalized switch
        {
            BoundDeclarationPattern declaration => RewriteUnionDeclaration(declaration, inputType),
            BoundConstantPattern constant => RewriteUnionConstant(constant, inputType),
            _ => normalized
        };
    }

    private BoundPattern RewriteGuarded(BoundGuardedPattern node, TypeSymbol? inputType)
    {
        var pattern = Rewrite(node.Pattern, inputType);
        var guard = node.GuardPattern is { } test ? Rewrite(test, inputType) : null;
        var expression = node.GuardExpression is { } value ? visitor.VisitExpression(value) : null;
        return ReferenceEquals(pattern, node.Pattern) && ReferenceEquals(guard, node.GuardPattern) &&
            ReferenceEquals(expression, node.GuardExpression)
            ? node
            : new BoundGuardedPattern(pattern, guard, expression, node.Reason);
    }

    private BoundPattern RewriteBinary(BoundBinaryPattern node, TypeSymbol? inputType)
    {
        var left = Rewrite(node.Left, inputType);
        var right = Rewrite(node.Right, inputType);
        if (ReferenceEquals(left, node.Left) && ReferenceEquals(right, node.Right))
            return node;

        return node is BoundAndPattern ? new BoundAndPattern(left, right) : new BoundOrPattern(left, right);
    }

    private BoundPattern RewriteNot(BoundNotPattern node, TypeSymbol? inputType)
    {
        var pattern = Rewrite(node.Pattern, inputType);
        return ReferenceEquals(pattern, node.Pattern) ? node : new BoundNotPattern(pattern);
    }

    private BoundPattern RewriteMember(BoundUnionMemberPattern node)
    {
        var pattern = Rewrite(node.Pattern, node.MemberType);
        return ReferenceEquals(pattern, node.Pattern)
            ? node
            : new BoundUnionMemberPattern(node.UnionType, node.MemberType, node.TryGetMethod, pattern, node.Reason);
    }

    private BoundConstantPattern NullConstant(BoundExpressionReason reason)
        => new(new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, nullType), reason: reason);

    private BoundPattern RewriteRange(BoundRangePattern node)
    {
        BoundPattern? lower = null;
        if (node.LowerBound is { } start)
            lower = new BoundComparisonPattern(node.Type, BoundComparisonPatternOperator.GreaterThanOrEqual,
                visitor.VisitExpression(start) ?? start, node.Reason);

        if (node.UpperBound is not { } end)
            return lower ?? new BoundDiscardPattern(node.Type, node.Reason);

        var op = node.IsUpperExclusive
            ? BoundComparisonPatternOperator.LessThan
            : BoundComparisonPatternOperator.LessThanOrEqual;
        var upper = new BoundComparisonPattern(node.Type, op, visitor.VisitExpression(end) ?? end, node.Reason);
        return lower is null ? upper : new BoundAndPattern(lower, upper);
    }

    private BoundPattern RewriteProperty(BoundPropertyPattern node)
    {
        if (node.Properties.Length != 0 || node.Designator is not null)
            return node;

        return node.NarrowedType is { } narrowed
            ? new BoundDeclarationPattern(narrowed, new BoundDiscardDesignator(narrowed), node.Reason)
            : new BoundNotPattern(NullConstant(node.Reason));
    }

    private BoundConstantPattern RewriteConstant(BoundConstantPattern node)
    {
        if (node.Expression is not { } value)
            return node;

        var expression = visitor.VisitExpression(value) ?? value;
        return ReferenceEquals(expression, value)
            ? node
            : new BoundConstantPattern(expression, node.Designator, node.Reason);
    }

    private static BoundPattern RewriteUnionDeclaration(BoundDeclarationPattern node, TypeSymbol input)
    {
        var declared = node.DeclaredType;
        if (declared.TypeKind is TypeKind.Error or TypeKind.Null)
            return node;

        var inputCase = input.TryGetUnionCase();
        if (inputCase is not null && UnionPatternTargets.MatchesDeclaration(input, declared))
            return node;

        var union = input.TryGetUnion() ?? inputCase?.Union;
        var members = union?.MemberTypes ?? default;
        if (union is null || members.IsDefaultOrEmpty)
            return node;

        foreach (var member in members)
        {
            if (UnionPatternTargets.MatchesDeclaration(member, declared) &&
                UnionPatternAccessors.ForLowering(input, union, member) is { } accessor)
                return new BoundUnionMemberPattern(input, member, accessor, node);
        }

        return node;
    }

    private static BoundPattern RewriteUnionConstant(BoundConstantPattern node, TypeSymbol input)
    {
        var union = input.TryGetUnion() ?? input.TryGetUnionCase()?.Union;
        var members = union?.MemberTypes ?? default;
        if (union is null || members.IsDefaultOrEmpty)
            return node;

        var comparison = node.Type.TypeKind == TypeKind.Null
            ? node.Type
            : node.LiteralType?.UnderlyingType ?? node.Expression?.Type;
        if (comparison is null || comparison.TypeKind == TypeKind.Error)
            return node;

        BoundPattern? matches = null;
        foreach (var member in members)
        {
            if (!UnionPatternTargets.MatchesConstant(member, comparison))
                continue;

            if (UnionPatternAccessors.ForLowering(input, union, member) is not { } accessor)
                continue;

            var match = new BoundUnionMemberPattern(input, member, accessor, node);
            matches = matches is null ? match : new BoundOrPattern(matches, match);
        }

        return matches ?? node;
    }
}
