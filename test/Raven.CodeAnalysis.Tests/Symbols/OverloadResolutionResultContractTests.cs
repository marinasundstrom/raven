using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadResolutionResultContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SelectedMethodControlsSuccess(bool selected)
    {
        var method = selected ? Make<MethodSymbol>(SymbolKind.Method, "Run") : null;
        var result = new OverloadResolutionResult(method);
        Assert.Same(method, result.Method);
        Assert.Equal(selected, result.Success);
        Assert.False(result.IsAmbiguous);
        Assert.False(result.AmbiguousCandidates.IsDefault);
        Assert.Empty(result.AmbiguousCandidates);
        Assert.Null(result.ConstraintFailure);
        Assert.Null(result.ConstraintFailureCandidate);
    }

    [Fact]
    public void DefaultResultIsUnsuccessfulWithoutAmbiguity()
    {
        var result = default(OverloadResolutionResult);
        Assert.False(result.Success);
        Assert.False(result.IsAmbiguous);
        Assert.True(result.AmbiguousCandidates.IsDefault);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void EmptyAmbiguityInputsNormalizeToTheEmptyArray(bool useDefault)
    {
        var result = OverloadResolutionResult.Ambiguous(useDefault ? default : ImmutableArray<MethodSymbol>.Empty);
        Assert.False(result.Success);
        Assert.False(result.IsAmbiguous);
        Assert.False(result.AmbiguousCandidates.IsDefault);
        Assert.Empty(result.AmbiguousCandidates);
    }

    [Fact]
    public void AmbiguousCandidatesPreserveOrderAndIdentity()
    {
        var first = Make<MethodSymbol>(SymbolKind.Method, "First");
        var second = Make<MethodSymbol>(SymbolKind.Method, "Second");
        var candidates = ImmutableArray.Create(first, second);
        var result = OverloadResolutionResult.Ambiguous(candidates);
        Assert.True(result.IsAmbiguous);
        Assert.False(result.Success);
        Assert.Null(result.Method);
        Assert.Equal(candidates, result.AmbiguousCandidates);
        Assert.Null(result.ConstraintFailure);
        Assert.Null(result.ConstraintFailureCandidate);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ConstraintEvidenceDoesNotRedefineSelectedMethodSuccess(bool selected)
    {
        var candidate = Make<MethodSymbol>(SymbolKind.Method, "Candidate");
        var failure = new TypeArgumentConstraintFailure("int", "class", "T", "Run<T>");
        var result = new OverloadResolutionResult(selected ? candidate : null, failure, candidate);
        Assert.Equal(selected, result.Success);
        Assert.Equal(failure, result.ConstraintFailure);
        Assert.Same(candidate, result.ConstraintFailureCandidate);
        var withoutCandidate = new OverloadResolutionResult(null, failure);
        Assert.Equal(failure, withoutCandidate.ConstraintFailure);
        Assert.Null(withoutCandidate.ConstraintFailureCandidate);
    }

    [Fact]
    public void ConstraintFailureRetainsRecordEqualityCopyAndDeconstruction()
    {
        var failure = new TypeArgumentConstraintFailure("int", "class", "T", "Run<T>");
        Assert.Equal(failure, new TypeArgumentConstraintFailure("int", "class", "T", "Run<T>"));
        Assert.Equal(failure.GetHashCode(), new TypeArgumentConstraintFailure("int", "class", "T", "Run<T>").GetHashCode());
        var (argument, constraint, parameter, generic) = failure;
        Assert.Equal(("int", "class", "T", "Run<T>"), (argument, constraint, parameter, generic));
        Assert.NotEqual(failure, failure with { Constraint = "struct" });
    }
}
