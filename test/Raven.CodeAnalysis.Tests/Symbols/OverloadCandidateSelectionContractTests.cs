using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadCandidateSelectionContractTests
{
    [Fact]
    public void EmptyCandidatesHaveNoWinnerOrAmbiguity()
    {
        Assert.Null(OverloadCandidateSelection.Select([], new Services(), out var ambiguous));
        Assert.Empty(ambiguous);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void LowerConversionScoreWinsRegardlessOfOrder(bool reverse)
    {
        var best = Candidate("Best", 0);
        var worse = Candidate("Worse", 1);
        AssertWinner(best, reverse ? [worse, best] : [best, worse]);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void InstanceWinsEqualScoreAgainstExtension(bool reverse)
    {
        var instance = Candidate("Instance");
        var extension = Candidate("Extension", extension: true);
        AssertWinner(instance, reverse ? [extension, instance] : [instance, extension]);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NormalFormWinsEqualScoreAgainstExpanded(bool reverse)
    {
        var normal = Candidate("Normal");
        var expanded = Candidate("Expanded", expanded: true);
        AssertWinner(normal, reverse ? [expanded, normal] : [normal, expanded]);
    }

    [Fact]
    public void HigherPriorityPrunesWithinDeclaringGroupBeforeScores()
    {
        var low = Candidate("Low", 0);
        var high = Candidate("High", 10);
        var services = new Services();
        services.Priorities[high.Method] = 1;
        AssertWinner(high, [low, high], services);
    }

    [Fact]
    public void PriorityDoesNotPruneOtherDeclaringTypes()
    {
        var low = Candidate("Low", 0);
        var high = Candidate("High", 10);
        var services = new Services();
        services.Priorities[high.Method] = 1;
        services.Groups[high.Method] = "Other";
        AssertWinner(low, [low, high], services);
    }

    [Fact]
    public void ExtensionPriorityGroupsIgnoreDeclaringTypes()
    {
        var low = Candidate("Low", 0, extension: true);
        var high = Candidate("High", 10, extension: true);
        var services = new Services();
        services.Priorities[high.Method] = 1;
        services.Groups[high.Method] = "Other";
        AssertWinner(high, [low, high], services);
    }

    [Fact]
    public void SpecificityBreaksScoreTies()
    {
        var a = Candidate("A");
        var b = Candidate("B");
        var services = new Services();
        services.Better.Add((b.Method, a.Method));
        AssertWinner(b, [a, b], services);
        AssertWinner(b, [b, a], services);
    }

    [Fact]
    public void EquivalentLookupIdentitiesDoNotDuplicateAmbiguityEntries()
    {
        var a = Candidate("A");
        var b = Candidate("B");
        var duplicate = Candidate("B");
        OverloadCandidateSelection.Select([a, b, duplicate], new Services(), out var ambiguous);
        Assert.Equal(new[] { "A", "B" }, ambiguous.Select(m => m.Name));
    }

    [Fact]
    public void IdenticalCandidateDoesNotBecomeAmbiguous()
    {
        var a = Candidate("A");
        AssertWinner(a, [a, a]);
    }

    [Theory]
    [InlineData(0, 1, 2)]
    [InlineData(0, 2, 1)]
    [InlineData(1, 0, 2)]
    [InlineData(1, 2, 0)]
    [InlineData(2, 0, 1)]
    [InlineData(2, 1, 0)]
    public void ImprovingOneAmbiguousCandidateDoesNotDiscardAnother(int first, int second, int third)
    {
        var a = Candidate("A");
        var b = Candidate("B");
        var c = Candidate("C");
        var all = new[] { a, b, c };
        var services = new Services();
        services.Better.Add((c.Method, a.Method));
        OverloadCandidateSelection.Select([all[first], all[second], all[third]], services, out var ambiguous);
        Assert.Equal(new[] { "B", "C" }, ambiguous.Select(m => m.Name).Order());
    }

    [Fact]
    public void AUniversalWinnerClearsEarlierAmbiguity()
    {
        var a = Candidate("A");
        var b = Candidate("B");
        var c = Candidate("C");
        var services = new Services();
        services.Better.UnionWith([(c.Method, a.Method), (c.Method, b.Method)]);
        AssertWinner(c, [a, b, c], services);
    }

    [Fact]
    public void CyclicSpecificityRemainsAmbiguous()
    {
        var a = Candidate("A");
        var b = Candidate("B");
        var c = Candidate("C");
        var services = new Services();
        services.Better.UnionWith([(a.Method, b.Method), (b.Method, c.Method), (c.Method, a.Method)]);
        OverloadCandidateSelection.Select([a, b, c], services, out var ambiguous);
        Assert.Equal(3, ambiguous.Length);
    }

    [Fact]
    public void CancellationPropagates()
    {
        Assert.Throws<OperationCanceledException>(() => OverloadCandidateSelection.Select([Candidate("A")], new Services { Cancel = true }, out _));
    }

    private static readonly TypeSymbol ResultType = Make<TypeSymbol>(SymbolKind.Type, "Result");

    private static ApplicableOverloadCandidate Candidate(string name, int score = 0, bool extension = false, bool expanded = false)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(method, "get_ReturnType", ResultType);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(method, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        return new(method, score, extension, expanded);
    }

    private static void AssertWinner(ApplicableOverloadCandidate expected, ApplicableOverloadCandidate[] candidates, Services? services = null)
    {
        var result = OverloadCandidateSelection.Select(candidates, services ?? new Services(), out var ambiguous);
        Assert.Equal(expected, result);
        Assert.Empty(ambiguous);
    }

    private sealed class Services : OverloadCandidateSelectionServices
    {
        public bool Cancel { get; init; }
        public Dictionary<MethodSymbol, int> Priorities { get; } = [];
        public Dictionary<MethodSymbol, string> Groups { get; } = [];
        public HashSet<(MethodSymbol, MethodSymbol)> Better { get; } = [];
        public void ThrowIfCancellationRequested() { if (Cancel) throw new OperationCanceledException(); }
        public int GetPriority(MethodSymbol method) => Priorities.GetValueOrDefault(method);
        public string GetLookupIdentity(MethodSymbol method) => method.Name;
        public string? GetDeclaringTypeIdentity(MethodSymbol method) => Groups.GetValueOrDefault(method, "Default");
        public bool IsMoreSpecific(MethodSymbol candidate, MethodSymbol current) => Better.Contains((candidate, current));
    }
}
