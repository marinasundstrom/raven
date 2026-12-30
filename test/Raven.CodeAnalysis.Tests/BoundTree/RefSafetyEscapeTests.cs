using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Text;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class RefSafetyEscapeTests
{
    private readonly NamedTypeSymbol _type = Named("Core", "Example.Buffer");
    private readonly SourceMethodSymbol _method;
    private readonly Location _location = Location.Create("source.rvn", new TextSpan(3, 5), default);

    public RefSafetyEscapeTests()
    {
        Set(_type, "get_IsRefLikeType", true);
        Set(_type, "get_IsValueType", true);
        Set(_type, "get_Arity", 0);
        Set(_type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        _method = new SourceMethodSymbol("Run", _type, [], _type, null, null, [], []);
    }

    [Fact]
    public void MatchCombinesDistinctArmOriginsAndKeepsTheEscapingExpression()
    {
        var parameter = Parameter(ScopedKind.ScopedValue);
        var result = Match(new BoundParameterAccess(parameter), StackValue());
        var violations = RefSafetyAnalysis.Analyze(new BoundReturnStatement(result)).Violations;
        Assert.Collection(violations,
            stack =>
            {
                Assert.Equal(RefSafetyViolationKind.StackAllocationEscape, stack.Kind);
                Assert.Same(result, stack.Expression);
                Assert.Null(stack.Origin);
            },
            scoped =>
            {
                Assert.Equal(RefSafetyViolationKind.ScopedValueEscape, scoped.Kind);
                Assert.Same(result, scoped.Expression);
                Assert.Same(parameter, scoped.Origin);
            });
    }

    [Fact]
    public void ScrutineeAndOrdinaryArmResultsDoNotEscape()
    {
        var value = new BoundDefaultValueExpression(_type);
        var result = new BoundMatchExpression(StackValue(), [Arm(value)], _type);
        Assert.Empty(RefSafetyAnalysis.Analyze(result, true).Violations);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ImplicitBlockResultFollowsLocalAssignmentOnlyWhenEscaping(bool escapes)
    {
        var local = Local();
        var access = new BoundLocalAccess(local);
        var assignment = new BoundLocalAssignmentExpression(local, access, StackValue(), _type);
        var block = new BoundBlockExpression([
            new BoundExpressionStatement(assignment),
            new BoundExpressionStatement(new BoundVariableExpression(local))
        ], _type);
        var violations = RefSafetyAnalysis.Analyze(block, escapes).Violations;
        Assert.Equal(escapes ? 1 : 0, violations.Length);
    }

    [Theory]
    [InlineData(ScopedKind.None, true)]
    [InlineData(ScopedKind.ScopedValue, false)]
    public void InvocationOnlyPropagatesUnscopedArguments(ScopedKind kind, bool escapes)
    {
        _method.SetParameters([Parameter(kind)]);
        var invocation = new BoundInvocationExpression(_method, [StackValue()]);
        var violations = RefSafetyAnalysis.Analyze(new BoundReturnExpression(invocation, _type)).Violations;
        Assert.Equal(escapes ? 1 : 0, violations.Length);
    }

    [Fact]
    public void RefFieldRetainsLocalAddressThroughMatch()
    {
        var local = Local();
        var field = Make<FieldSymbol>(SymbolKind.Field, "reference");
        Set(field, "get_Type", _type);
        Set(field, "get_RefKind", RefKind.Ref);
        var address = new BoundAddressOfExpression(new BoundLocalAccess(Local()));
        var write = new BoundFieldAssignmentExpression(new BoundLocalAccess(local), field, address, _type);
        var body = new BoundBlockStatement([
            new BoundExpressionStatement(write),
            new BoundReturnStatement(Match(new BoundDefaultValueExpression(_type), new BoundLocalAccess(local)))
        ]);
        var violation = Assert.Single(RefSafetyAnalysis.Analyze(body).Violations);
        Assert.Equal(RefSafetyViolationKind.LocalReferenceEscape, violation.Kind);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ReferenceWritesOnlyPropagateRefLikeValues(bool refLike)
    {
        Set(_type, "get_IsRefLikeType", refLike);
        var destination = new SourceParameterSymbol("output", _type, _method, null, null, [], [], refKind: RefKind.Out);
        var source = Parameter(ScopedKind.ScopedRef);
        var write = new BoundParameterAssignmentExpression(destination, new BoundParameterAccess(destination),
            new BoundParameterAccess(source), _type);
        var violations = RefSafetyAnalysis.Analyze(write).Violations;
        Assert.Equal(refLike ? 1 : 0, violations.Length);
    }

    [Fact]
    public void AliasDiagnosticPointsToTheAliasAndNamesTheScopedParameter()
    {
        var local = Local();
        var parameter = Parameter(ScopedKind.ScopedValue);
        var body = new BoundBlockStatement([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, new BoundParameterAccess(parameter))]),
            new BoundReturnStatement(new BoundLocalAccess(local))
        ]);
        var diagnostics = new DiagnosticBag();
        RefSafetyDiagnosticReporter.Report(body, Location.None, false, diagnostics);
        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Same(_location, diagnostic.Location);
        Assert.Equal(CompilerDiagnostics.ScopedValueCannotEscape.Id, diagnostic.Id);
        Assert.Equal("input", Assert.Single(diagnostic.GetMessageArgs()));
    }

    [Fact]
    public void NestedFunctionChecksItsOwnReturns()
    {
        var body = new BoundReturnExpression(StackValue(), _type);
        var lambda = new BoundFunctionExpression([], _type, body, _method, _type, [], []);
        Assert.Empty(RefSafetyAnalysis.Analyze(lambda).Violations);
        Assert.Single(RefSafetyAnalysis.Analyze(body).Violations);
    }

    private SourceLocalSymbol Local() => new("alias", _type, true, _method, null, null, [_location], []);

    private SourceParameterSymbol Parameter(ScopedKind kind) =>
        new("input", _type, _method, null, null, [], [], scopedKind: kind);

    private BoundStackAllocExpression StackValue() => new(_type, new BoundDefaultValueExpression(_type), _type);

    private BoundMatchArm Arm(BoundExpression value) => new(new BoundDiscardPattern(_type), null, new BoundRequiredResultExpression(value));

    private BoundMatchExpression Match(BoundExpression first, BoundExpression second) =>
        new(new BoundDefaultValueExpression(_type), [Arm(first), Arm(second)], _type);
}
