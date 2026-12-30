using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class MatchExhaustivenessContractTests
{
    private readonly Services _services = new();

    [Theory]
    [InlineData(false, "true")]
    [InlineData(true, "false")]
    public void BooleanDomainReportsTheMissingAlternative(bool value, string missing)
    {
        var type = Plain(SpecialType.System_Boolean);
        var info = Evaluate(type, Constant(type, value));
        Assert.False(info.IsExhaustive);
        Assert.False(info.HasCatchAll);
        Assert.Equal(missing, Assert.Single(info.MissingCases));
        Assert.True(Evaluate(type, Constant(type, value), Constant(type, !value)).IsExhaustive);
        Assert.Empty(_services.Conversions);
    }

    [Theory]
    [InlineData("or", true)]
    [InlineData("and", false)]
    [InlineData("not", false)]
    public void BooleanLogicalPatternsUseSetCoverage(string operation, bool complete)
    {
        var type = Plain(SpecialType.System_Boolean);
        var yes = Constant(type, true);
        var no = Constant(type, false);
        BoundPattern pattern = operation switch
        {
            "or" => new BoundOrPattern(yes, no),
            "and" => new BoundAndPattern(yes, no),
            _ => new BoundNotPattern(yes)
        };
        Assert.Equal(complete, Evaluate(type, pattern).IsExhaustive);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void GuardsControlCoverageAndCatchAllReporting(bool guard)
    {
        var type = Plain(SpecialType.System_Boolean);
        var pattern = new BoundDiscardPattern(type);
        var arm = new BoundMatchArm(pattern, Constant(type, guard).Expression, Literal(type, 0));
        var evaluator = Evaluator();
        var info = evaluator.Evaluate(SyntaxFactory.IdentifierName("x"), Literal(type, 0), [arm], default);
        Assert.Equal(guard, info.IsExhaustive);
        Assert.Equal(guard, info.HasCatchAll);
        var ignored = evaluator.Evaluate(SyntaxFactory.IdentifierName("x"), Literal(type, 0), [arm], new(true));
        Assert.False(ignored.IsExhaustive);
        Assert.Equal(guard, ignored.HasCatchAll);
    }

    [Fact]
    public void EmptyBooleanDomainReportsTrueThenFalse()
        => Assert.Equal(new[] { "true", "false" }, Evaluate(Plain(SpecialType.System_Boolean)).MissingCases);

    [Fact]
    public void ErrorScrutineeShortCircuitsWithoutUsingServices()
    {
        var info = Evaluate(Plain(kind: TypeKind.Error));
        Assert.True(info.IsExhaustive);
        Assert.False(info.HasCatchAll);
        Assert.Empty(info.MissingCases);
        Assert.Empty(_services.Conversions);
    }

    [Fact]
    public void NullTypeExpressionsUseTheSemanticKindContract()
    {
        var type = _services.NullTypeSymbol;
        Assert.Equal("null", Assert.Single(Evaluate(type).MissingCases));
        var pattern = new BoundConstantPattern(new BoundTypeExpression(type));
        Assert.True(Evaluate(type, pattern).IsExhaustive);
    }

    [Fact]
    public void UnitDomainUsesItsSingletonValue()
    {
        var type = Plain(SpecialType.System_Unit);
        Assert.Equal("()", Assert.Single(Evaluate(type).MissingCases));
        Assert.True(Evaluate(type, new BoundConstantPattern(new BoundUnitExpression(type))).IsExhaustive);
    }

    [Fact]
    public void UnitDeclarationDelegatesConversionInSourceToDestinationOrder()
    {
        var unit = Plain(SpecialType.System_Unit);
        var destination = Plain(SpecialType.System_Object);
        _services.Convert = (_, _) => new Conversion(isImplicit: true, isBoxing: true);
        var pattern = new BoundDeclarationPattern(destination, new BoundDiscardDesignator(destination));
        Assert.True(Evaluate(unit, pattern).IsExhaustive);
        var call = Assert.Single(_services.Conversions);
        Assert.Same(unit, call.Source);
        Assert.Same(destination, call.Destination);
        Assert.True(call.IncludeUserDefined);
    }

    [Fact]
    public void ExplicitConversionDoesNotMakeUnitDeclarationTotal()
    {
        var unit = Plain(SpecialType.System_Unit);
        var destination = Plain();
        _services.Convert = (_, _) => new Conversion(isImplicit: false);
        Assert.False(Evaluate(unit, new BoundDeclarationPattern(destination, new BoundDiscardDesignator(destination))).IsExhaustive);
    }

    [Fact]
    public void NumericDomainUsesTheIntervalCoverageHelper()
    {
        var type = Plain(SpecialType.System_Int32);
        var negative = new BoundComparisonPattern(type, BoundComparisonPatternOperator.LessThan, Literal(type, 0));
        Assert.Equal("0..", Assert.Single(Evaluate(type, negative).MissingCases));
        var positive = new BoundComparisonPattern(type, BoundComparisonPatternOperator.GreaterThanOrEqual, Literal(type, 0));
        Assert.True(Evaluate(type, negative, positive).IsExhaustive);
    }

    [Fact]
    public void EnumMissingNamesAreSortedAndCombinatorsAreRespected()
    {
        var type = Named("Color", TypeKind.Enum);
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
        Assert.Equal(new[] { "Blue", "Red" }, Evaluate(type).MissingCases);
        var redPattern = new BoundConstantPattern(new BoundFieldAccess(red));
        Assert.Equal("Blue", Assert.Single(Evaluate(type, redPattern).MissingCases));
        Assert.Equal("Red", Assert.Single(Evaluate(type, new BoundNotPattern(redPattern)).MissingCases));
        Assert.True(Evaluate(type, new BoundOrPattern(redPattern, new BoundNotPattern(redPattern))).IsExhaustive);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void RuntimeEnumCoverageIncludesUnnamedValues(bool nullable, bool complement)
    {
        var type = Named("Color", TypeKind.Enum);
        Set(type, "get_EnumUnderlyingType", Plain(SpecialType.System_Int32));
        var red = Make<FieldSymbol>(SymbolKind.Field, "Red");
        Set(red, "get_Type", type);
        Set(red, "get_IsConst", true);
        Set(red, "GetConstantValue", 0);
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(red));
        var redPattern = new BoundConstantPattern(new BoundFieldAccess(red));
        var patterns = new List<BoundPattern> { redPattern };
        if (complement)
            patterns.Add(new BoundNotPattern(redPattern));
        TypeSymbol inputType = type;
        if (nullable)
        {
            inputType = Annotated(type);
            Set(inputType, "get_IsNullable", true);
            Set(inputType, "get_UnderlyingSymbol", type);
            patterns.Add(new BoundConstantPattern(new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, _services.NullTypeSymbol)));
        }

        Assert.True(Evaluate(inputType, patterns.ToArray()).IsExhaustive);
        var evaluator = new MatchExhaustivenessEvaluator(_services, _ => null, includeUnnamedEnumValues: true);
        var info = evaluator.Evaluate(SyntaxFactory.IdentifierName("x"), Literal(inputType, 0),
            patterns.Select(pattern => new BoundMatchArm(pattern, null, Literal(type, 0))).ToImmutableArray(), default);
        Assert.Equal(complement, info.IsExhaustive);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void RuntimeEnumDomainsAreNotEnumeratedAsOnlyNamedFields(bool nestedInTuple)
    {
        var type = Named("Color", TypeKind.Enum);
        var red = Make<FieldSymbol>(SymbolKind.Field, "Red");
        Set(red, "get_Type", type);
        Set(red, "get_IsConst", true);
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(red));
        TypeSymbol inputType = type;
        if (nestedInTuple)
        {
            var tuple = Named("Tuple", TypeKind.Struct);
            Set(tuple, "get_IsTupleType", true);
            var element = Make<FieldSymbol>(SymbolKind.Field, "Item1");
            Set(element, "get_Type", type);
            Set(tuple, "get_TupleElements", ImmutableArray.Create(element));
            inputType = tuple;
        }

        Assert.True(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(inputType, [], (_, _) => false, out var namedCovered));
        Assert.False(namedCovered);
        Assert.False(NestedUnionPatternCoverage.TryAreFiniteValuesCovered(inputType, [], (_, _) => false, out _, includeUnnamedEnumValues: true));
    }

    [Fact]
    public void TupleCoverageRequiresEveryFiniteCombination()
    {
        var boolean = Plain(SpecialType.System_Boolean);
        var tuple = Named("Tuple", TypeKind.Struct);
        Set(tuple, "get_IsTupleType", true);
        var first = Make<FieldSymbol>(SymbolKind.Field, "Item1");
        var second = Make<FieldSymbol>(SymbolKind.Field, "Item2");
        Set(first, "get_Type", boolean);
        Set(second, "get_Type", boolean);
        Set(tuple, "get_TupleElements", ImmutableArray.Create(first, second));
        BoundPattern Pair(bool left, bool right) => new BoundPositionalPattern(tuple, [Constant(boolean, left), Constant(boolean, right)]);
        Assert.False(Evaluate(tuple, Pair(false, false), Pair(true, true)).IsExhaustive);
        Assert.True(Evaluate(tuple, Pair(false, false), Pair(false, true), Pair(true, false), Pair(true, true)).IsExhaustive);
    }

    [Fact]
    public void RestOnlySequenceCaptureIsCatchAll()
    {
        var type = Plain();
        var pattern = new BoundPositionalPattern(type, [new BoundDiscardPattern(type)], restIndex: 0,
            elementKinds: [BoundPositionalPattern.SequenceElementKind.RestSegment], isSequence: true);
        Assert.True(MatchExhaustivenessEvaluator.IsCatchAllPattern(type, pattern));
        Assert.True(Evaluate(type, pattern).IsExhaustive);
    }

    [Fact]
    public void NullableBooleanRetainsNullUntilExplicitlyCovered()
    {
        var boolean = Named("Boolean", TypeKind.Struct);
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        var nullable = Annotated(boolean);
        Set(nullable, "get_IsNullable", true);
        Set(nullable, "get_UnderlyingSymbol", boolean);
        var values = new[] { Constant(boolean, false), Constant(boolean, true) };
        Assert.Equal("null", Assert.Single(Evaluate(nullable, values).MissingCases));
        var nil = new BoundConstantPattern(new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, _services.NullTypeSymbol));
        Assert.True(Evaluate(nullable, [.. values, nil]).IsExhaustive);
    }

    [Fact]
    public void MatchExpressionAndStatementOverloadsAgree()
    {
        var type = Plain(SpecialType.System_Boolean);
        var value = Literal(type, true);
        ImmutableArray<BoundMatchArm> arms = [new(new BoundDiscardPattern(type), null, value)];
        var syntax = SyntaxFactory.IdentifierName("x");
        var evaluator = Evaluator();
        var expression = evaluator.Evaluate(syntax, new BoundMatchExpression(value, arms, type), default);
        var statement = evaluator.Evaluate(syntax, new BoundMatchStatement(value, arms), default);
        Assert.Equal(expression, statement);
        Assert.True(expression.IsExhaustive);
    }

    [Fact]
    public void DiscriminatedUnionMissingCasesAreSortedAndPayloadsAccumulate()
    {
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        ConfigureNamed(union, TypeKind.Class);
        Set(union, "get_IsUnion", true);
        Set(union, "get_MemberTypes", ImmutableArray<TypeSymbol>.Empty);
        Set(union, "get_ContentMayBeNull", false);
        var boolean = Plain(SpecialType.System_Boolean);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", boolean);
        var some = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Some", TypeKind.Class);
        var none = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "None", TypeKind.Class);
        foreach (var variant in new[] { some, none })
        {
            ConfigureNamed(variant, TypeKind.Class);
            Set(variant, "get_IsUnionCase", true);
            Set(variant, "get_Union", union);
        }
        Set(some, "get_Ordinal", 0);
        Set(none, "get_Ordinal", 1);
        Set(some, "get_ConstructorParameters", ImmutableArray.Create(parameter));
        Set(none, "get_ConstructorParameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(some, none));
        Assert.Equal(new[] { "None", "Some" }, Evaluate(union).MissingCases);
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGet");
        var noValue = new BoundCasePattern(none, method, []);
        var yes = new BoundCasePattern(some, method, [Constant(boolean, true)]);
        var no = new BoundCasePattern(some, method, [Constant(boolean, false)]);
        Assert.Equal("Some", Assert.Single(Evaluate(union, noValue, yes).MissingCases));
        Assert.True(Evaluate(union, noValue, yes, no).IsExhaustive);
    }

    [Fact]
    public void ParenthesizedUnionAccumulatesBooleanLiteralsAndRetainsNull()
    {
        var boolean = Plain(SpecialType.System_Boolean);
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        ConfigureNamed(union, TypeKind.Class);
        Set(union, "get_IsUnion", true);
        Set(union, "get_ContentMayBeNull", true);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray<UnionCaseTypeSymbol>.Empty);
        Set(union, "get_MemberTypes", ImmutableArray.Create(boolean));
        var yes = Constant(boolean, true);
        var no = Constant(boolean, false);
        Assert.Equal("null", Assert.Single(Evaluate(union, yes, no).MissingCases));
        var nullPattern = new BoundConstantPattern(new BoundTypeExpression(_services.NullTypeSymbol));
        Assert.True(Evaluate(union, yes, no, nullPattern).IsExhaustive);
    }

    [Fact]
    public void StructuralUnionPropertyPatternDoesNotCoverSemanticNull()
    {
        var boolean = Plain(SpecialType.System_Boolean);
        var union = Make<StructuralUnionTypeSymbol>(SymbolKind.Type, "bool | null", TypeKind.Class);
        Set(union, "get_IsNullable", false);
        Set(union, "get_ConstituentTypes", ImmutableArray.Create(boolean, _services.NullTypeSymbol));
        var pattern = new BoundPropertyPattern(boolean, boolean, null, null, []);
        Assert.Equal("null", Assert.Single(Evaluate(union, pattern).MissingCases));
    }

    [Fact]
    public void SealedHierarchyRequiresEachConcreteLeaf()
    {
        var root = Named("Root", TypeKind.Class);
        var alpha = Named("Alpha", TypeKind.Class);
        var beta = Named("Beta", TypeKind.Class);
        Set(root, "get_IsAbstract", true);
        Set(root, "get_IsSealedHierarchy", true);
        Set(root, "get_PermittedDirectSubtypes", ImmutableArray.Create(beta, alpha));
        Assert.Equal(new[] { "Alpha", "Beta" }, Evaluate(root).MissingCases);
        var pattern = new BoundDeclarationPattern(alpha, new BoundDiscardDesignator(alpha));
        Assert.Equal("Beta", Assert.Single(Evaluate(root, pattern).MissingCases));
        Assert.True(Evaluate(root, pattern, new BoundDeclarationPattern(beta, new BoundDiscardDesignator(beta))).IsExhaustive);
    }

    [Theory]
    [InlineData(0, false)]
    [InlineData(1, true)]
    [InlineData(2, false)]
    public void ExtensionDeconstructionRequiresExactArityAfterSkippingReceiver(int count, bool exhaustive)
    {
        var boolean = Plain(SpecialType.System_Boolean);
        var receiver = Make<ParameterSymbol>(SymbolKind.Parameter, "self");
        Set(receiver, "get_Type", Plain(SpecialType.System_Object));
        var value = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(value, "get_Type", boolean);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Deconstruct");
        Set(method, "get_IsExtensionMethod", true);
        Set(method, "get_Parameters", ImmutableArray.Create(receiver, value));
        var pattern = new BoundDeconstructPattern(boolean, boolean, null, method, Enumerable.Repeat<BoundPattern>(new BoundDiscardPattern(boolean), count).ToImmutableArray());
        var union = Make<StructuralUnionTypeSymbol>(SymbolKind.Type, "bool", TypeKind.Class);
        Set(union, "get_IsNullable", false);
        Set(union, "get_ConstituentTypes", ImmutableArray.Create(boolean));
        Assert.Equal(exhaustive, Evaluate(union, pattern).IsExhaustive);
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(true, true)]
    [InlineData(false, false)]
    public void UnionMemberDeconstructionResolvesCasesFromMethodOrMember(bool methodCarriesCase, bool byReference)
    {
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        ConfigureNamed(union, TypeKind.Class);
        Set(union, "get_IsUnion", true);
        Set(union, "get_ContentMayBeNull", false);
        Set(union, "get_MemberTypes", ImmutableArray<TypeSymbol>.Empty);
        var integer = Plain(SpecialType.System_Int32);
        var argument = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(argument, "get_Type", integer);
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Some", TypeKind.Class);
        ConfigureNamed(variant, TypeKind.Class);
        Set(variant, "get_IsUnionCase", true);
        Set(variant, "get_Union", union);
        Set(variant, "get_Ordinal", 0);
        Set(variant, "get_ConstructorParameters", ImmutableArray.Create(argument));
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(variant));
        var resultParameter = Make<ParameterSymbol>(SymbolKind.Parameter, "result");
        Set(resultParameter, "get_Type", byReference ? new RefTypeSymbol(variant) : variant);
        var tryGet = Make<MethodSymbol>(SymbolKind.Method, "TryGet");
        Set(tryGet, "get_Parameters", methodCarriesCase ? ImmutableArray.Create(resultParameter) : ImmutableArray<ParameterSymbol>.Empty);
        var deconstruct = Make<MethodSymbol>(SymbolKind.Method, "Deconstruct");
        Set(deconstruct, "get_IsExtensionMethod", false);
        Set(deconstruct, "get_Parameters", ImmutableArray.Create(argument));
        var nested = new BoundDeconstructPattern(variant, variant, null, deconstruct, [new BoundDiscardPattern(integer)]);
        Assert.True(Evaluate(union, new BoundUnionMemberPattern(union, variant, tryGet, nested)).IsExhaustive);
    }

    [Fact]
    public void MissingAlternativePointsToMatchKeyword()
    {
        var type = Plain(SpecialType.System_Boolean);
        var match = ParseMatch("true => 1");
        var diagnostic = Assert.Single(Report(match, type, -1, Constant(type, true)));
        Assert.Equal("RAV2100", diagnostic.Id);
        Assert.Equal(match.MatchKeyword.Span, diagnostic.Location.SourceSpan);
    }

    [Fact]
    public void OnlyEarlierArmsCanMakeACatchAllRedundant()
    {
        var type = Plain(SpecialType.System_Boolean);
        var yes = Constant(type, true);
        var no = Constant(type, false);
        var discard = new BoundDiscardPattern(type);
        var match = ParseMatch("true => 1\nfalse => 2\n_ => 3");
        var diagnostic = Assert.Single(Report(match, type, 2, yes, no, discard));
        Assert.Equal("RAV2103", diagnostic.Id);
        Assert.Equal(match.Arms[2].Pattern.Span, diagnostic.Location.SourceSpan);

        var earlier = ParseMatch("true => 1\n_ => 2\nfalse => 3");
        Assert.Empty(Report(earlier, type, 1, yes, discard, no));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void LaterTotalArmCompletesPartialLeafCoverage(bool includeOtherLeaf)
    {
        var root = Named("Root", TypeKind.Class);
        var leaf = Named("Leaf", TypeKind.Class);
        var other = Named("Other", TypeKind.Class);
        Set(root, "get_IsAbstract", true);
        Set(root, "get_IsSealedHierarchy", true);
        Set(root, "get_PermittedDirectSubtypes", ImmutableArray.Create(leaf, other));
        var boolean = Plain(SpecialType.System_Boolean);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Flag");
        var partial = new BoundPropertyPattern(root, leaf, null, null,
            [new BoundPropertySubpattern(property, boolean, Constant(boolean, true))]);
        var total = new BoundDeclarationPattern(leaf, new BoundDiscardDesignator(leaf));
        var match = ParseMatch("Leaf { Flag: true } => 1\nLeaf => 2" + (includeOtherLeaf ? "\nOther => 3" : ""));
        var diagnostics = includeOtherLeaf
            ? Report(match, root, -1, partial, total, new BoundDeclarationPattern(other, new BoundDiscardDesignator(other)))
            : Report(match, root, -1, partial, total);

        if (includeOtherLeaf)
            Assert.Empty(diagnostics);
        else
            Assert.Equal("RAV2100", Assert.Single(diagnostics).Id);
    }

    [Fact]
    public void PartialLeafCoverageIsReportedOnceAlongsideMissingCases()
    {
        var root = Named("Root", TypeKind.Class);
        var leaf = Named("Leaf", TypeKind.Class);
        Set(root, "get_IsAbstract", true);
        Set(root, "get_IsSealedHierarchy", true);
        Set(root, "get_PermittedDirectSubtypes", ImmutableArray.Create(leaf));
        var boolean = Plain(SpecialType.System_Boolean);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Flag");
        var partial = new BoundPropertyPattern(root, leaf, null, null,
            [new BoundPropertySubpattern(property, boolean, Constant(boolean, true))]);
        var match = ParseMatch("Leaf { Flag: true } => 1\nLeaf { Flag: true } => 2");
        var diagnostics = Report(match, root, -1, partial, partial);
        Assert.Equal(2, diagnostics.Length);
        Assert.Equal(match.MatchKeyword.Span, Assert.Single(diagnostics, d => d.Id == "RAV2100").Location.SourceSpan);
        Assert.Equal(match.Arms[0].Pattern.Span, Assert.Single(diagnostics, d => d.Id == "RAV2110").Location.SourceSpan);
    }

    private static MatchExpressionSyntax ParseMatch(string arms)
        => SyntaxTree.ParseText($"let answer = match value {{\n{arms}\n}}").GetRoot()
            .DescendantNodes().OfType<MatchExpressionSyntax>().Single();

    private Diagnostic[] Report(MatchExpressionSyntax match, TypeSymbol type, int catchAllIndex, params BoundPattern[] patterns)
    {
        var diagnostics = new DiagnosticBag();
        var arms = patterns.Select(pattern => new BoundMatchArm(pattern, null, Literal(type, 0))).ToImmutableArray();
        Evaluator().ReportDiagnostics(match, match.Arms, Literal(type, 0), arms, type, catchAllIndex, diagnostics);
        return diagnostics.AsEnumerable().ToArray();
    }

    private MatchExhaustivenessEvaluator Evaluator() => new(_services, _ => throw new InvalidOperationException("Unexpected syntax binding"));

    private MatchExhaustivenessInfo Evaluate(TypeSymbol type, params BoundPattern[] patterns)
        => Evaluator().Evaluate(SyntaxFactory.IdentifierName("x"), Literal(type, 0),
            patterns.Select(pattern => new BoundMatchArm(pattern, null, Literal(type, 0))).ToImmutableArray(), default);

    private static BoundLiteralExpression Literal(TypeSymbol type, object value) => new(BoundLiteralExpressionKind.NumericLiteral, value, type);

    private static BoundConstantPattern Constant(TypeSymbol type, bool value)
        => new(new BoundLiteralExpression(value ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral, value, type));

    private static TypeSymbol Plain(SpecialType specialType = SpecialType.None, TypeKind kind = TypeKind.Struct)
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, kind == TypeKind.Null ? "null" : specialType.ToString(), kind);
        Set(type, "ToFullyQualifiedMetadataName", type.Name);
        Set(type, "get_SpecialType", specialType);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsValueType", kind == TypeKind.Struct);
        return type;
    }

    private static NamedTypeSymbol Named(string name, TypeKind kind)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, kind);
        ConfigureNamed(type, kind);
        return type;
    }

    private static void ConfigureNamed(NamedTypeSymbol type, TypeKind kind)
    {
        Set(type, "ToFullyQualifiedMetadataName", type.Name);
        Set(type, "get_IsAbstract", false);
        Set(type, "get_IsClosed", false);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsValueType", kind == TypeKind.Struct || kind == TypeKind.Enum);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        Set(type, "get_IsTupleType", false);
        Set(type, "get_IsSealedHierarchy", false);
        Set(type, "get_PermittedDirectSubtypes", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
    }

    private sealed class Services : MatchExhaustivenessServices
    {
        public TypeSymbol NullTypeSymbol { get; } = Plain(kind: TypeKind.Null);
        public List<(TypeSymbol Source, TypeSymbol Destination, bool IncludeUserDefined)> Conversions { get; } = new();
        public Func<TypeSymbol, TypeSymbol, Conversion> Convert { get; set; } =
            (source, destination) => ReferenceEquals(source, destination) ? new Conversion(isImplicit: true, isIdentity: true) : Conversion.None;
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Conversions.Add((source, destination, includeUserDefined));
            return Convert(source, destination);
        }
    }
}
