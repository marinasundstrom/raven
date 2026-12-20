using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed partial class MatchExhaustivenessEvaluator
{
    internal void ReportDiagnostics(SyntaxNode matchSyntax, SyntaxList<MatchArmSyntax> armSyntaxes,
        BoundExpression scrutinee, ImmutableArray<BoundMatchArm> arms, TypeSymbol scrutineeType,
        int catchAllIndex, DiagnosticBag diagnostics)
    {
        var result = Evaluate(matchSyntax, scrutinee, arms, default);
        if (!result.IsExhaustive)
        {
            if (catchAllIndex < 0)
                ReportPartialCoverage(armSyntaxes, arms, scrutineeType, diagnostics);

            var location = matchSyntax switch
            {
                MatchExpressionSyntax expression => expression.MatchKeyword.GetLocation(),
                PostfixMatchExpressionSyntax postfix => postfix.MatchKeyword.GetLocation(),
                MatchStatementSyntax statement => statement.MatchKeyword.GetLocation(),
                _ => Location.None
            };
            foreach (var missing in result.MissingCases)
                diagnostics.ReportMatchExpressionNotExhaustive(missing, location);

            return;
        }

        if (!result.HasCatchAll || catchAllIndex < 0)
            return;

        // Only preceding arms count, and they must cover unnamed enum values too.
        var reachability = new MatchExhaustivenessEvaluator(_services, _getBoundNode, includeUnnamedEnumValues: true);
        if (!reachability.Evaluate(matchSyntax, scrutinee, arms.Slice(0, catchAllIndex), default).IsExhaustive)
            return;

        if (scrutineeType.TryGetUnion() is { TypeKind: TypeKind.Struct } &&
            StructUnionDefaultStateFlow.ContentsMayBeDefault(scrutinee, matchSyntax, _getBoundNode))
            return;

        diagnostics.ReportMatchExpressionCatchAllRedundant(armSyntaxes[catchAllIndex].Pattern.GetLocation());
    }

    private void ReportPartialCoverage(SyntaxList<MatchArmSyntax> armSyntaxes, ImmutableArray<BoundMatchArm> arms,
        TypeSymbol scrutineeType, DiagnosticBag diagnostics)
    {
        if (!TypeCoverageHelper.TryGetSealedHierarchy(scrutineeType, out var root, out var projected))
            return;

        var leaves = TypeCoverageHelper.GetSealedHierarchyCoverageTypes(root, projected);
        var remaining = new HashSet<TypeSymbol>(leaves.Cast<TypeSymbol>(), TypeSymbolReferenceComparer.Instance);
        // A later arm can complete an earlier partial pattern for the same leaf.
        foreach (var arm in arms)
        {
            if (BoundNodeFacts.MatchArmGuardGuaranteesMatch(arm.Guard))
                RemoveCoveredUnionMembers(remaining, arm.Pattern);
        }

        HashSet<string>? reported = null;
        for (var i = 0; i < arms.Length; i++)
        {
            var arm = arms[i];
            if (!BoundNodeFacts.MatchArmGuardGuaranteesMatch(arm.Guard))
                continue;

            if (GetPartialTypeName(remaining, arm.Pattern) is { } name &&
                (reported ??= new(StringComparer.Ordinal)).Add(name))
                diagnostics.ReportMatchArmPatternNotFullyCovered(name, armSyntaxes[i].Pattern.GetLocation());
        }
    }

    private string? GetPartialTypeName(HashSet<TypeSymbol> remaining, BoundPattern pattern)
    {
        var target = pattern switch
        {
            BoundDeconstructPattern deconstruct => deconstruct.NarrowedType ?? deconstruct.ReceiverType,
            BoundDictionaryPattern dictionary => dictionary.ReceiverType,
            BoundPropertyPattern property => property.NarrowedType ?? property.ReceiverType,
            BoundPositionalPattern positional => positional.Type,
            BoundDeclarationPattern declaration => declaration.DeclaredType,
            _ => null
        };
        if (target is null)
            return null;

        var targetType = UnwrapAlias(target);
        foreach (var member in remaining)
        {
            var candidate = UnwrapAlias(member);
            if (IsAssignable(targetType, candidate) && !IsTotalPattern(candidate, pattern))
                return candidate.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        }

        return null;
    }
}
