using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class NestedUnionCoverageContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void BooleanAlternativesRequireBothValues(bool first)
    {
        var type = Boolean();
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(type, [Constant(type, first)], NeverTotal, out var incomplete));
        Assert.False(incomplete);
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(type, [Constant(type, first), Constant(type, !first)], NeverTotal, out var complete));
        Assert.True(complete);
    }

    [Theory]
    [InlineData("or", true)]
    [InlineData("and", false)]
    [InlineData("not", false)]
    public void BooleanCombinatorsPreserveSetOperations(string operation, bool expected)
    {
        var type = Boolean();
        var yes = Constant(type, true);
        var no = Constant(type, false);
        BoundPattern pattern = operation switch
        {
            "or" => new BoundOrPattern(yes, no),
            "and" => new BoundAndPattern(yes, no),
            _ => new BoundNotPattern(yes)
        };
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(type, [pattern], NeverTotal, out var covered));
        Assert.Equal(expected, covered);
    }

    [Fact]
    public void NonFiniteInputDoesNotEnumeratePatterns()
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "Unknown");
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        Assert.False(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(type, Unexpected(), NeverTotal, out var covered));
        Assert.False(covered);
        static IEnumerable<BoundPattern> Unexpected()
        {
            yield return Fail();
            static BoundPattern Fail() => throw new InvalidOperationException("Unknown domain must not inspect patterns.");
        }
    }

    [Fact]
    public void TotalPatternCallbackCoversFiniteDomain()
    {
        var type = Boolean();
        var pattern = Constant(type, true);
        var calls = 0;
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(type, [pattern], (input, candidate) =>
        {
            Assert.Same(type, input);
            Assert.Same(pattern, candidate);
            calls++;
            return true;
        }, out var covered));
        Assert.True(covered);
        Assert.Equal(2, calls);
    }

    [Fact]
    public void UnionPayloadPatternsAccumulateUntilBothBooleanAlternativesAreCovered()
    {
        var boolean = Boolean();
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", boolean);
        var union = Union();
        var variant = Case(union, 0, parameter);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(variant));
        var remaining = new HashSet<UnionCaseTypeSymbol> { variant };
        var accumulated = new Dictionary<UnionCaseTypeSymbol, List<BoundCasePattern>>();
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGet");
        NestedUnionPatternCoverage.AccumulateAndRemoveCoveredCase(remaining,
            new BoundCasePattern(variant, method, [Constant(boolean, true)]), union, accumulated, NeverTotal);
        Assert.Single(remaining);
        NestedUnionPatternCoverage.AccumulateAndRemoveCoveredCase(remaining,
            new BoundCasePattern(variant, method, [Constant(boolean, false)]), union, accumulated, NeverTotal);
        Assert.Empty(remaining);
        Assert.Equal(2, accumulated[variant].Count);
    }

    [Fact]
    public void OrCasePatternsAccumulateBothBranchesInOrder()
    {
        var boolean = Boolean();
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", boolean);
        var union = Union();
        var variant = Case(union, 0, parameter);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(variant));
        var remaining = new HashSet<UnionCaseTypeSymbol> { variant };
        var accumulated = new Dictionary<UnionCaseTypeSymbol, List<BoundCasePattern>>();
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGet");
        var left = new BoundCasePattern(variant, method, [Constant(boolean, true)]);
        var right = new BoundCasePattern(variant, method, [Constant(boolean, false)]);
        NestedUnionPatternCoverage.AccumulateAndRemoveCoveredCase(remaining,
            new BoundOrPattern(left, right), union, accumulated, NeverTotal);
        Assert.Empty(remaining);
        Assert.Equal(new[] { left, right }, accumulated[variant]);
    }

    [Fact]
    public void ParameterlessCasesAreCoveredAndUnmatchedCasesAreIgnored()
    {
        var union = Union();
        var variant = Case(union, 0);
        var other = Case(union, 1);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(variant));
        var remaining = new HashSet<UnionCaseTypeSymbol> { variant };
        var accumulated = new Dictionary<UnionCaseTypeSymbol, List<BoundCasePattern>>();
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGet");
        NestedUnionPatternCoverage.AccumulateAndRemoveCoveredCase(remaining,
            new BoundCasePattern(other, method, []), union, accumulated, NeverTotal);
        Assert.Single(remaining);
        Assert.Empty(accumulated);
        NestedUnionPatternCoverage.AccumulateAndRemoveCoveredCase(remaining,
            new BoundCasePattern(variant, method, []), union, accumulated, NeverTotal);
        Assert.Empty(remaining);
    }

    [Fact]
    public void ConstructedCasesCompareThroughOriginalDefinition()
    {
        var union = Union();
        var original = Case(union, 0);
        var constructed = Case(union, 99);
        Set(constructed, "get_OriginalDefinition", original);
        Assert.True(NestedUnionPatternCoverage.AreSameCase(original, constructed));
        Assert.False(NestedUnionPatternCoverage.AreSameCase(original, Case(union, 1)));
    }

    [Fact]
    public void FailedCaseConstantLookupPublishesNull()
    {
        Assert.False(NestedUnionPatternCoverage.TryGetParameterlessUnionCaseValue(Constant(Boolean(), true), out var result));
        Assert.Null(result);
    }

    [Fact]
    public void TupleCoverageRequiresCartesianProductRatherThanIndividualColumns()
    {
        var boolean = Boolean();
        var tuple = Tuple(boolean, boolean);
        BoundPattern Pair(bool left, bool right) => new BoundPositionalPattern(tuple, [Constant(boolean, left), Constant(boolean, right)]);
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(tuple, [Pair(false, false), Pair(true, true)], NeverTotal, out var diagonal));
        Assert.False(diagonal);
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(tuple,
            [Pair(false, false), Pair(false, true), Pair(true, false), Pair(true, true)], NeverTotal, out var all));
        Assert.True(all);
    }

    [Theory]
    [InlineData(8, true)]
    [InlineData(9, false)]
    public void TupleEnumerationRespectsCombinationBudget(int dimensions, bool enumerable)
    {
        var tuple = Tuple(Enumerable.Repeat(Boolean(), dimensions).ToArray());
        Assert.Equal(enumerable, NestedUnionPatternCoverage.TryAreFiniteValuesCovered(tuple, [], NeverTotal, out var covered));
        Assert.False(covered);
    }

    [Theory]
    [InlineData(16, true)]
    [InlineData(17, false)]
    public void NestedDomainsRespectRecursionBudget(int depth, bool enumerable)
    {
        TypeSymbol type = Boolean();
        for (var i = 0; i < depth; i++) type = Tuple(type);
        Assert.Equal(enumerable, NestedUnionPatternCoverage.TryAreFiniteValuesCovered(type, [], NeverTotal, out var covered));
        Assert.False(covered);
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(false, false)]
    public void GuardsMustGuaranteeMatching(bool guardValue, bool expected)
    {
        var type = Boolean();
        var either = new BoundOrPattern(Constant(type, false), Constant(type, true));
        var guarded = new BoundGuardedPattern(either, null, Constant(type, guardValue).Expression);
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(type, [guarded], NeverTotal, out var covered));
        Assert.Equal(expected, covered);
    }

    [Fact]
    public void EnumDomainRequiresEachConstantField()
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "Color", TypeKind.Enum);
        FieldSymbol Field(string name)
        {
            var field = Make<FieldSymbol>(SymbolKind.Field, name);
            Set(field, "get_Type", type);
            Set(field, "get_IsConst", true);
            return field;
        }
        var red = Field("Red");
        var blue = Field("Blue");
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(red, blue));
        var redPattern = new BoundConstantPattern(new BoundFieldAccess(red));
        var bluePattern = new BoundConstantPattern(new BoundFieldAccess(blue));
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(type, [redPattern], NeverTotal, out var incomplete));
        Assert.False(incomplete);
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(type, [redPattern, bluePattern], NeverTotal, out var complete));
        Assert.True(complete);
    }

    [Fact]
    public void ParameterlessUnionConstantResolvesAndCoversItsCase()
    {
        var union = Union();
        var variant = Case(union, 0);
        Set(variant, "get_IsUnionCase", true);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(variant));
        var pattern = new BoundConstantPattern(new BoundUnionCaseExpression(union, variant, null, []));
        Assert.True(NestedUnionPatternCoverage.TryGetParameterlessUnionCaseValue(pattern, out var found));
        Assert.Same(variant, found);
        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(union, [pattern], NeverTotal, out var covered));
        Assert.True(covered);
    }

    private static NamedTypeSymbol Tuple(params TypeSymbol[] elements)
    {
        var tuple = Make<NamedTypeSymbol>(SymbolKind.Type, "Tuple", TypeKind.Struct);
        Set(tuple, "get_IsTupleType", true);
        var fields = elements.Select((type, index) =>
        {
            var field = Make<FieldSymbol>(SymbolKind.Field, "Item" + index);
            Set(field, "get_Type", type);
            return field;
        }).ToImmutableArray();
        Set(tuple, "get_TupleElements", fields);
        return tuple;
    }

    private static bool NeverTotal(TypeSymbol type, BoundPattern pattern) => false;

    private static TypeSymbol Boolean()
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "Boolean", TypeKind.Struct);
        Set(type, "get_SpecialType", SpecialType.System_Boolean);
        return type;
    }

    private static BoundConstantPattern Constant(TypeSymbol type, bool value)
        => new(new BoundLiteralExpression(value ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral, value, type));

    private static UnionSymbol Union()
    {
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        Set(union, "get_IsUnion", true);
        Set(union, "get_IsUnionCase", false);
        Set(union, "get_IsTupleType", false);
        return union;
    }

    private static UnionCaseTypeSymbol Case(UnionSymbol union, int ordinal, params ParameterSymbol[] parameters)
    {
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Case" + ordinal, TypeKind.Class);
        Set(variant, "get_Union", union);
        Set(variant, "get_Ordinal", ordinal);
        Set(variant, "get_ConstructorParameters", parameters.ToImmutableArray());
        return variant;
    }
}
