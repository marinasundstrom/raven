using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitIsPatternExpression(BoundIsPatternExpression node)
    {
        var expression = (BoundExpression)VisitExpression(node.Expression)!;
        var pattern = RewritePatternForMatch(node.Pattern, expression.Type, GetCompilation());
        var booleanType = (TypeSymbol)VisitSymbol(node.BooleanType)!;

        return node.Update(expression, pattern, booleanType, node.Reason);
    }

    private BoundPattern RewritePatternForMatch(
        BoundPattern pattern,
        TypeSymbol? inputType,
        Compilation compilation)
    {
        pattern = pattern switch
        {
            BoundGuardedPattern guardedPattern => RewriteGuardedPatternForMatch(guardedPattern, inputType, compilation),
            BoundAndPattern andPattern => new BoundAndPattern(
                RewritePatternForMatch(andPattern.Left, inputType, compilation),
                RewritePatternForMatch(andPattern.Right, inputType, compilation)),
            BoundOrPattern orPattern => new BoundOrPattern(
                RewritePatternForMatch(orPattern.Left, inputType, compilation),
                RewritePatternForMatch(orPattern.Right, inputType, compilation)),
            BoundNotPattern notPattern => new BoundNotPattern(
                RewritePatternForMatch(notPattern.Pattern, inputType, compilation)),
            BoundUnionMemberPattern unionMemberPattern => RewriteUnionMemberPatternForMatch(unionMemberPattern, compilation),
            BoundConstantPattern constantPattern => RewriteConstantPatternForMatch(constantPattern),
            BoundPropertyPattern propertyPattern => RewritePropertyPatternForMatch(propertyPattern, compilation),
            BoundRangePattern rangePattern => RewriteRangePatternForMatch(rangePattern),
            _ => RewriteNullDiscardPattern(pattern, compilation)
        };

        if (TryRewriteUnionDeclarationPattern(pattern, inputType, out var rewrittenDeclarationPattern))
            return rewrittenDeclarationPattern;

        return TryRewriteUnionConstantPattern(pattern, inputType, out var rewrittenPattern)
            ? rewrittenPattern
            : pattern;
    }

    private BoundPattern RewriteGuardedPatternForMatch(
        BoundGuardedPattern guardedPattern,
        TypeSymbol? inputType,
        Compilation compilation)
    {
        var pattern = RewritePatternForMatch(guardedPattern.Pattern, inputType, compilation);
        var guardPattern = guardedPattern.GuardPattern is null
            ? null
            : RewritePatternForMatch(guardedPattern.GuardPattern, inputType, compilation);
        var guardExpression = guardedPattern.GuardExpression is null
            ? null
            : (BoundExpression?)VisitExpression(guardedPattern.GuardExpression);

        return new BoundGuardedPattern(pattern, guardPattern, guardExpression, guardedPattern.Reason);
    }

    private BoundPattern RewriteUnionMemberPatternForMatch(
        BoundUnionMemberPattern unionMemberPattern,
        Compilation compilation)
    {
        var pattern = RewritePatternForMatch(unionMemberPattern.Pattern, unionMemberPattern.MemberType, compilation);
        return ReferenceEquals(pattern, unionMemberPattern.Pattern)
            ? unionMemberPattern
            : new BoundUnionMemberPattern(
                unionMemberPattern.UnionType,
                unionMemberPattern.MemberType,
                unionMemberPattern.TryGetMethod,
                pattern,
                unionMemberPattern.Reason);
    }

    private static BoundPattern RewriteNullDiscardPattern(BoundPattern pattern, Compilation compilation)
    {
        if (pattern is BoundDeclarationPattern
            {
                Type: NullTypeSymbol,
                Designator: BoundDiscardDesignator
            } declarationPattern)
        {
            var nullLiteral = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null!, compilation.NullTypeSymbol);
            return new BoundConstantPattern(nullLiteral, reason: declarationPattern.Reason);
        }

        return pattern;
    }

    private BoundPattern RewriteRangePatternForMatch(BoundRangePattern rangePattern)
    {
        var lowerBound = rangePattern.LowerBound is null
            ? null
            : VisitExpression(rangePattern.LowerBound) ?? rangePattern.LowerBound;
        var upperBound = rangePattern.UpperBound is null
            ? null
            : VisitExpression(rangePattern.UpperBound) ?? rangePattern.UpperBound;

        BoundPattern? lowerPattern = lowerBound is null
            ? null
            : new BoundComparisonPattern(
                rangePattern.Type,
                BoundComparisonPatternOperator.GreaterThanOrEqual,
                lowerBound,
                rangePattern.Reason);

        BoundPattern? upperPattern = upperBound is null
            ? null
            : new BoundComparisonPattern(
                rangePattern.Type,
                rangePattern.IsUpperExclusive
                    ? BoundComparisonPatternOperator.LessThan
                    : BoundComparisonPatternOperator.LessThanOrEqual,
                upperBound,
                rangePattern.Reason);

        return (lowerPattern, upperPattern) switch
        {
            ({ } lower, { } upper) => new BoundAndPattern(lower, upper),
            ({ } lower, null) => lower,
            (null, { } upper) => upper,
            _ => new BoundDiscardPattern(rangePattern.Type, rangePattern.Reason)
        };
    }

    private static BoundPattern RewritePropertyPatternForMatch(BoundPropertyPattern propertyPattern, Compilation compilation)
    {
        if (propertyPattern.Properties.Length != 0 || propertyPattern.Designator is not null)
            return propertyPattern;

        if (propertyPattern.NarrowedType is not null)
            return new BoundDeclarationPattern(
                propertyPattern.NarrowedType,
                new BoundDiscardDesignator(propertyPattern.NarrowedType),
                propertyPattern.Reason);

        var nullLiteral = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null!, compilation.NullTypeSymbol);
        return new BoundNotPattern(new BoundConstantPattern(nullLiteral, reason: propertyPattern.Reason));
    }

    private BoundPattern RewriteConstantPatternForMatch(BoundConstantPattern constantPattern)
    {
        if (constantPattern.Expression is null)
            return constantPattern;

        var expression = VisitExpression(constantPattern.Expression) ?? constantPattern.Expression;
        return ReferenceEquals(expression, constantPattern.Expression)
            ? constantPattern
            : new BoundConstantPattern(expression, constantPattern.Designator, constantPattern.Reason);
    }

    private bool TryRewriteUnionDeclarationPattern(
        BoundPattern pattern,
        TypeSymbol? inputType,
        out BoundPattern rewrittenPattern)
    {
        rewrittenPattern = pattern;

        if (pattern is not BoundDeclarationPattern declarationPattern || inputType is null)
            return false;

        var declaredType = declarationPattern.DeclaredType;
        if (declaredType.TypeKind is TypeKind.Error or TypeKind.Null)
            return false;

        var inputCase = inputType.TryGetUnionCase();
        if (inputCase is not null &&
            UnionPatternTargets.MatchesDeclaration(inputType, declaredType))
        {
            return false;
        }

        var unionType = inputType.TryGetUnion()
            ?? inputCase?.Union;

        var members = unionType?.MemberTypes ?? default;
        if (unionType is null || members.IsDefaultOrEmpty)
            return false;

        foreach (var memberType in members)
        {
            if (!UnionPatternTargets.MatchesDeclaration(memberType, declaredType))
                continue;

            var tryGetMethod = FindTryGetMethod(inputType, unionType, memberType);
            if (tryGetMethod is null)
                continue;

            rewrittenPattern = new BoundUnionMemberPattern(inputType, memberType, tryGetMethod, declarationPattern);
            return true;
        }

        return false;
    }

    private bool TryRewriteUnionConstantPattern(
        BoundPattern pattern,
        TypeSymbol? inputType,
        out BoundPattern rewrittenPattern)
    {
        rewrittenPattern = pattern;

        if (pattern is not BoundConstantPattern constantPattern || inputType is null)
            return false;

        var unionType = inputType.TryGetUnion()
            ?? inputType.TryGetUnionCase()?.Union;

        var members = unionType?.MemberTypes ?? default;
        if (unionType is null || members.IsDefaultOrEmpty)
            return false;

        var patternType = GetConstantPatternComparisonType(constantPattern);
        if (patternType is null || patternType.TypeKind == TypeKind.Error)
            return false;

        BoundPattern? matches = null;
        foreach (var memberType in members)
        {
            if (!UnionPatternTargets.MatchesConstant(memberType, patternType))
                continue;

            var tryGetMethod = FindTryGetMethod(inputType, unionType, memberType);
            if (tryGetMethod is null)
                continue;

            var match = new BoundUnionMemberPattern(inputType, memberType, tryGetMethod, constantPattern);
            matches = matches is null ? match : new BoundOrPattern(matches, match);
        }

        if (matches is null)
            return false;

        rewrittenPattern = matches;
        return true;
    }

    private static TypeSymbol? GetConstantPatternComparisonType(BoundConstantPattern constantPattern)
    {
        if (constantPattern.Type.TypeKind == TypeKind.Null)
            return constantPattern.Type;

        if (constantPattern.LiteralType is not null)
            return constantPattern.LiteralType.UnderlyingType;

        return constantPattern.Expression?.Type;
    }

    private static MethodSymbol? FindTryGetMethod(
        TypeSymbol? lookupType,
        UnionSymbol unionType,
        TypeSymbol targetType)
    {
        // Provider patterns select their interface accessors during emission.
        if (lookupType is NamedTypeSymbol namedProvider && UnionFacts.GetMemberProvider(namedProvider) is not null)
            return null;

        var targetCaseType = targetType.GetNonNullableType();
        var targetUnion = (NamedTypeSymbol)UnwrapAlias((NamedTypeSymbol)unionType);
        var targetUnionCase = targetType.TryGetUnionCase();

        bool MatchesTargetCase(MethodSymbol method)
        {
            if (method.IsStatic || method.Parameters.Length != 1)
                return false;

            var parameter = method.Parameters[0];
            if (parameter.RefKind is not (RefKind.Out or RefKind.Ref))
                return false;

            var parameterType = parameter.GetByRefElementType().GetNonNullableType();
            if (parameterType.MetadataIdentityEquals(targetCaseType))
                return true;

            var parameterCase = parameterType.TryGetUnionCase();
            if (parameterCase is not null)
            {
                var parameterUnion = (NamedTypeSymbol)UnwrapAlias((NamedTypeSymbol)parameterCase.Union);
                return targetUnionCase is not null &&
                    parameterCase.Ordinal == targetUnionCase.Ordinal &&
                    UnionPatternTargets.SameCarrier(parameterUnion, targetUnion);
            }

            return SymbolEqualityComparer.Default.Equals(parameterType, targetCaseType);
        }

        var candidateTypes = new List<NamedTypeSymbol>();

        void AddCandidate(NamedTypeSymbol? candidate)
        {
            if (candidate is null)
                return;

            candidate = (NamedTypeSymbol)UnwrapAlias(candidate);

            if (candidateTypes.Any(t => SymbolEqualityComparer.Default.Equals(t, candidate)))
                return;

            candidateTypes.Add(candidate);

            if (candidate.ConstructedFrom is NamedTypeSymbol constructedFrom &&
                !SymbolEqualityComparer.Default.Equals(constructedFrom, candidate))
            {
                AddCandidate(constructedFrom);
            }
        }

        AddCandidate(unionType as NamedTypeSymbol);
        AddCandidate(targetType as NamedTypeSymbol);

        if (lookupType is NamedTypeSymbol namedLookup)
            AddCandidate(namedLookup);

        foreach (var candidate in candidateTypes)
        {
            var method = candidate
                .GetMembers("TryGetValue")
                .OfType<MethodSymbol>()
                .FirstOrDefault(MatchesTargetCase);

            if (method is not null)
                return method;
        }

        return null;
    }

    private static TypeSymbol UnwrapAlias(TypeSymbol type)
    {
        while (type.IsAlias && type.UnderlyingSymbol is TypeSymbol alias)
            type = alias;

        return type;
    }
}
