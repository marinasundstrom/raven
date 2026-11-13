using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class NumericPatternCoverageContractTests
{
    private readonly TypeSymbol _type = NumericType(SpecialType.System_Int32);

    [Theory]
    [InlineData((int)BoundComparisonPatternOperator.Equals, "..=1,3..")]
    [InlineData((int)BoundComparisonPatternOperator.NotEquals, "2")]
    [InlineData((int)BoundComparisonPatternOperator.LessThan, "2..")]
    [InlineData((int)BoundComparisonPatternOperator.LessThanOrEqual, "3..")]
    [InlineData((int)BoundComparisonPatternOperator.GreaterThan, "..=2")]
    [InlineData((int)BoundComparisonPatternOperator.GreaterThanOrEqual, "..=1")]
    public void ComparisonsPreserveInclusiveEndpoints(int op, string expected)
        => Assert.Equal(expected, string.Join(",", Missing(new BoundComparisonPattern(_type, (BoundComparisonPatternOperator)op, Literal(2)))));

    [Theory]
    [InlineData(true, "0,3..")]
    [InlineData(false, "0,4")]
    public void RangesDistinguishExclusiveUpperBound(bool exclusive, string expected)
        => Assert.Equal(expected, string.Join(",", Missing(new BoundRangePattern(_type, Literal(1), Literal(3), exclusive))));

    [Fact]
    public void OpenRangeAndComplementCoverTheDomain()
    {
        var range = new BoundRangePattern(_type, null, Literal(2));
        Assert.Equal("2..", Assert.Single(Missing(range)));
        Assert.Empty(Missing(new BoundOrPattern(range, new BoundNotPattern(range))));
        Assert.Equal("..=1", Assert.Single(Missing(new BoundNotPattern(range))));
    }

    [Fact]
    public void IntersectionPreservesOnlyOverlappingValues()
    {
        var low = new BoundComparisonPattern(_type, BoundComparisonPatternOperator.GreaterThan, Literal(0));
        var high = new BoundComparisonPattern(_type, BoundComparisonPatternOperator.LessThan, Literal(4));
        Assert.Equal(new[] { "0", "4" }, Missing(new BoundAndPattern(low, high)));
    }

    [Theory]
    [InlineData(true, "..=1,3..")]
    [InlineData(false, "..=4")]
    public void ArmGuardMustGuaranteeMatching(bool guard, string expected)
        => Assert.Equal(expected, string.Join(",", Evaluate([Arm(new BoundConstantPattern(Literal(2)), Boolean(guard))])));

    [Fact]
    public void PatternGuardIntersectsItsNestedPattern()
    {
        var pattern = new BoundGuardedPattern(new BoundRangePattern(_type, null, null),
            new BoundComparisonPattern(_type, BoundComparisonPatternOperator.LessThan, Literal(2)), Boolean(true));
        Assert.Equal("2..", Assert.Single(Missing(pattern)));
    }

    [Theory]
    [InlineData(false, true)]
    [InlineData(true, false)]
    public void CatchAllOptionControlsCoverage(bool ignore, bool complete)
        => Assert.Equal(complete, Evaluate([Arm(new BoundDiscardPattern(_type))], ignore).IsEmpty);

    [Fact]
    public void UnknownPatternFallsBackToCatchAllRatherThanGuessingIntervals()
    {
        var unknown = RuntimeRange();
        Assert.Equal("_", Assert.Single(Missing(unknown)));
        Assert.Empty(Evaluate([Arm(unknown), Arm(new BoundDiscardPattern(_type))]));
        Assert.Equal("_", Assert.Single(Evaluate([Arm(unknown), Arm(new BoundDiscardPattern(_type))], ignore: true)));
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, false)]
    [InlineData(true, true)]
    [InlineData(false, true)]
    public void FallbackHonorsConstantGuardOnLaterCatchAll(bool guard, bool ignore)
    {
        var unknown = RuntimeRange();
        var missing = Evaluate([Arm(unknown), Arm(new BoundDiscardPattern(_type), Boolean(guard))], ignore);
        Assert.Equal(guard && !ignore, missing.IsEmpty);
    }

    [Theory]
    [InlineData("literal")]
    [InlineData("constant")]
    [InlineData("field")]
    [InlineData("member")]
    public void NumericEndpointFormsUseTheirConstantValues(string form)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, "Two");
        Set(field, "get_Type", _type);
        Set(field, "GetConstantValue", 2);
        BoundExpression value = form switch
        {
            "constant" => new BoundConstantPattern(Literal(2)),
            "field" => new BoundFieldAccess(field),
            "member" => new BoundMemberAccessExpression(null, field),
            _ => Literal(2)
        };
        Assert.Equal("2..", Assert.Single(Missing(new BoundComparisonPattern(_type, BoundComparisonPatternOperator.LessThan, value))));
    }

    [Fact]
    public void CompleteCoverageDoesNotInspectFollowingMalformedArms()
        => Assert.Empty(Evaluate([Arm(new BoundDiscardPattern(_type)), null!]));

    [Fact]
    public void CharacterMissingCasesUseQuotedDisplay()
    {
        var type = NumericType(SpecialType.System_Char);
        var missing = NumericPatternCoverage.GetMissingCases(type, [], new('a', 'a'), default, IsCatchAll);
        Assert.Equal("'a'", Assert.Single(missing));
    }

    private BoundRangePattern RuntimeRange()
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "lower");
        Set(local, "get_Type", _type);
        return new BoundRangePattern(_type, new BoundLocalAccess(local), null);
    }

    private ImmutableArray<string> Missing(BoundPattern pattern) => Evaluate([Arm(pattern)]);

    private ImmutableArray<string> Evaluate(ImmutableArray<BoundMatchArm> arms, bool ignore = false)
        => NumericPatternCoverage.GetMissingCases(_type, arms, new(0, 4), new(ignore), IsCatchAll);

    private BoundMatchArm Arm(BoundPattern pattern, BoundExpression? guard = null) => new(pattern, guard, Literal(0));

    private BoundLiteralExpression Literal(int value) => new(BoundLiteralExpressionKind.NumericLiteral, value, _type);

    private BoundLiteralExpression Boolean(bool value)
        => new(value ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral, value, NumericType(SpecialType.System_Boolean));

    private static bool IsCatchAll(TypeSymbol type, BoundPattern pattern) => pattern is BoundDiscardPattern;

    private static TypeSymbol NumericType(SpecialType specialType)
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, specialType.ToString());
        Set(type, "get_SpecialType", specialType);
        return type;
    }
}
