using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadResolutionContractTests
{
    [Fact]
    public void CompilationExposesTheLoggerUsedByTheResolver()
    {
        var logger = new Logger();
        var options = new CompilationOptions().WithOverloadResolutionLogger(logger);
        var compilation = Compilation.Create("Logged", options);

        Assert.Same(logger, compilation.OverloadResolutionLogger);
        OverloadResolver.ResolveOverload([], [], compilation);
        Assert.Empty(Assert.Single(logger.Entries).Candidates);

        var silent = Compilation.Create("Silent", options.WithOverloadResolutionLogger(null));
        Assert.Null(silent.OverloadResolutionLogger);
        OverloadResolver.ResolveOverload([], [], silent);
        Assert.Single(logger.Entries);
    }

    [Fact]
    public void EmptyInputReturnsFailureAndCanLogEmptyResolution()
    {
        var services = new Services { Log = new Logger() };
        Assert.False(Resolve([], services).Success);
        var log = Assert.Single(services.Log.Entries);
        Assert.Empty(log.Candidates);
        Assert.Empty(log.Arguments);
        Assert.Null(log.SelectedMethod);
        Assert.Equal(0, services.FallbackCalls);
    }

    [Fact]
    public void DuplicateLookupIdentitiesAreInferredOnlyOnce()
    {
        var a = Method("A");
        var services = new Services();
        Assert.Same(a, Resolve([a, a], services).Method);
        Assert.Equal(1, services.Inferred.Count);
        Assert.Equal(1, services.Matched.Count);
        Assert.Null(services.LastComparisons);
    }

    [Fact]
    public void InferenceFailureDoesNotReachApplicability()
    {
        var method = Method("A");
        var services = new Services { Log = new Logger() };
        services.Constructions[method] = null;
        Assert.False(Resolve([method], services).Success);
        Assert.Empty(services.Matched);
        Assert.Equal(OverloadCandidateStatus.TypeInferenceFailed, Assert.Single(Assert.Single(services.Log.Entries).Candidates).Status);
    }

    [Fact]
    public void FirstConstraintFailureAndConstructedCandidateAreRetained()
    {
        var a = Method("A");
        var b = Method("B");
        var failure = new TypeArgumentConstraintFailure("A", "class", "T", "M");
        var services = new Services();
        services.Failures[a] = failure;
        services.Failures[b] = new("B", "struct", "U", "N");
        var result = Resolve([a, b], services);
        Assert.Equal(failure, result.ConstraintFailure);
        Assert.Same(a, result.ConstraintFailureCandidate);
        Assert.Empty(services.Matched);
    }

    [Fact]
    public void InferenceCanRetainFailureWithoutConstructedMethod()
    {
        var a = Method("A");
        var services = new Services();
        services.Constructions[a] = null;
        services.Failures[a] = new("A", "class", "T", "M");
        var result = Resolve([a], services);
        Assert.NotNull(result.ConstraintFailure);
        Assert.Null(result.ConstraintFailureCandidate);
    }

    [Theory]
    [InlineData(0, 1)]
    [InlineData(2, 1)]
    public void ArityRejectionPrecedesApplicability(int argumentCount, int parameterCount)
    {
        var services = new Services { Log = new Logger() };
        var method = Method("A", Enumerable.Range(0, parameterCount).Select(_ => P()).ToArray());
        Assert.False(Resolve([method], services, Enumerable.Range(0, argumentCount).Select(_ => Arg()).ToArray()).Success);
        Assert.Empty(services.Matched);
        Assert.Equal(OverloadCandidateStatus.InsufficientArguments, Assert.Single(Assert.Single(services.Log.Entries).Candidates).Status);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void TrailingOptionalOrCollectorAllowsOmittedArguments(bool collector)
    {
        var services = new Services();
        var method = Method("A", P(optional: !collector, collector: collector));
        Assert.Same(method, Resolve([method], services).Method);
    }

    [Fact]
    public void CollectorAllowsExcessArguments()
    {
        var services = new Services();
        var method = Method("A", P(collector: true));
        Assert.Same(method, Resolve([method], services, [Arg(), Arg(), Arg()]).Method);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ExtensionReceiverCountsOnlyWhenPresent(bool present)
    {
        var method = Method("A", P());
        Set(method, "get_IsExtensionMethod", true);
        var services = new Services();
        var result = Resolve([method], services, receiver: present ? Arg().Expression : null);
        Assert.Equal(present, result.Success);
        if (present) Assert.True(services.LastExtension);
    }

    [Fact]
    public void ApplicabilityFailureIsLoggedWithComparisonDetail()
    {
        var method = Method("A");
        var services = new Services { Log = new Logger() };
        services.Rejected.Add(method);
        Assert.False(Resolve([method], services).Success);
        var candidate = Assert.Single(Assert.Single(services.Log.Entries).Candidates);
        Assert.Equal(OverloadCandidateStatus.ArgumentMismatch, candidate.Status);
        Assert.Single(candidate.ParameterComparisons);
        Assert.Null(candidate.Score);
    }

    [Fact]
    public void ExplicitTypeArgumentsBypassFallback()
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "T");
        var services = new Services();
        OverloadResolution.Resolve([Method("A")], [], null, null, [type], services);
        Assert.Equal(0, services.FallbackCalls);
        Assert.Same(type, Assert.Single(services.LastExplicit));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ExplicitArgumentsAreResolvedOncePerCallEvenWhenEmpty(bool hasArguments)
    {
        var a = Method("A");
        var b = Method("B");
        var services = new Services { Fallback = hasArguments ? [Make<TypeSymbol>(SymbolKind.Type, "T")] : [] };
        Resolve([a, a, b], services);

        Assert.Equal(1, services.FallbackCalls);
        Assert.Equal([a, b], services.Inferred);
        Assert.Equal(services.Fallback, services.LastExplicit);

        services.Fallback = [Make<TypeSymbol>(SymbolKind.Type, "U")];
        Resolve([b], services);
        Assert.Equal(2, services.FallbackCalls);
        Assert.Equal(services.Fallback, services.LastExplicit);
    }

    [Fact]
    public void BestScoreMarksConstructedCandidateAndPreservesArgumentLog()
    {
        var original = Method("Original", P());
        var constructed = Method("Constructed", P());
        var other = Method("Other", P());
        var services = new Services { Log = new Logger() };
        services.Constructions[original] = constructed;
        services.Scores[other] = 2;
        var argument = Arg();
        var result = Resolve([original, other], services, [argument]);
        Assert.Same(constructed, result.Method);
        var log = Assert.Single(services.Log.Entries);
        Assert.Same(constructed, log.SelectedMethod);
        Assert.True(log.Candidates[0].IsBest);
        Assert.False(log.Candidates[1].IsBest);
        Assert.Same(original, log.Candidates[0].OriginalMethod);
        Assert.Same(constructed, log.Candidates[0].ConstructedMethod);
        Assert.Same(argument.Type, Assert.Single(log.Arguments).Type);
    }

    [Fact]
    public void AmbiguityMarksAllRemainingCandidates()
    {
        var services = new Services { Log = new Logger() };
        var result = Resolve([Method("A"), Method("B")], services);
        Assert.True(result.IsAmbiguous);
        Assert.Null(result.Method);
        Assert.Equal(2, result.AmbiguousCandidates.Length);
        var log = Assert.Single(services.Log.Entries);
        Assert.All(log.Candidates, c => Assert.True(c.IsAmbiguous));
        Assert.Equal(2, log.AmbiguousCandidates.Length);
    }

    [Fact]
    public void CancellationPrecedesInference()
    {
        var services = new Services { Cancel = true };
        Assert.Throws<OperationCanceledException>(() => Resolve([Method("A")], services));
        Assert.Empty(services.Inferred);
        Assert.Equal(0, services.FallbackCalls);
    }

    private static OverloadResolutionResult Resolve(MethodSymbol[] methods, Services services, BoundArgument[]? arguments = null, BoundExpression? receiver = null)
        => OverloadResolution.Resolve(methods, arguments ?? [], receiver, null, default, services);

    private static MethodSymbol Method(string name, params ParameterSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_Parameters", parameters.ToImmutableArray());
        Set(method, "get_IsExtensionMethod", false);
        return method;
    }

    private static ParameterSymbol P(bool optional = false, bool collector = false)
    {
        var p = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(p, "get_HasExplicitDefaultValue", optional);
        Set(p, "get_IsVarParams", collector);
        return p;
    }

    private static BoundArgument Arg() => new(new BoundDefaultValueExpression(Make<TypeSymbol>(SymbolKind.Type, "Value")), RefKind.None, "value");

    private sealed class Logger : IOverloadResolutionLogger
    {
        public List<OverloadResolutionLogEntry> Entries { get; } = [];
        public void Log(OverloadResolutionLogEntry entry) => Entries.Add(entry);
    }

    private sealed class Services : OverloadResolutionServices
    {
        public Logger? Log { get; init; }
        public IOverloadResolutionLogger? Logger => Log;
        public bool Cancel { get; init; }
        public ImmutableArray<TypeSymbol> Fallback { get; set; } = [];
        public int FallbackCalls { get; private set; }
        public bool LastExtension { get; private set; }
        public ImmutableArray<TypeSymbol> LastExplicit { get; private set; }
        public List<OverloadArgumentComparisonLog>? LastComparisons { get; private set; }
        public List<MethodSymbol> Inferred { get; } = [];
        public List<MethodSymbol> Matched { get; } = [];
        public Dictionary<MethodSymbol, MethodSymbol?> Constructions { get; } = [];
        public Dictionary<MethodSymbol, TypeArgumentConstraintFailure> Failures { get; } = [];
        public Dictionary<MethodSymbol, int> Scores { get; } = [];
        public HashSet<MethodSymbol> Rejected { get; } = [];
        public void ThrowIfCancellationRequested() { if (Cancel) throw new OperationCanceledException(); }
        public int GetPriority(MethodSymbol method) => 0;
        public string GetLookupIdentity(MethodSymbol method) => method.Name;
        public string? GetDeclaringTypeIdentity(MethodSymbol method) => "Default";
        public bool IsMoreSpecific(MethodSymbol candidate, MethodSymbol current) => false;
        public ImmutableArray<TypeSymbol> GetExplicitTypeArguments(SyntaxNode? callSyntax) { FallbackCalls++; return Fallback; }
        public MethodSymbol? InferCandidate(MethodSymbol candidate, BoundExpression? receiver, BoundArgument[] arguments,
            ImmutableArray<TypeSymbol> explicitTypeArguments, out TypeArgumentConstraintFailure? constraintFailure)
        {
            Inferred.Add(candidate);
            LastExplicit = explicitTypeArguments;
            constraintFailure = Failures.TryGetValue(candidate, out var failure) ? failure : null;
            return Constructions.TryGetValue(candidate, out var method) ? method : candidate;
        }
        public bool TryMatch(MethodSymbol method, BoundArgument[] arguments, BoundExpression? receiver, bool treatAsExtension,
            List<OverloadArgumentComparisonLog>? comparisons, out int score, out bool expanded)
        {
            Matched.Add(method);
            LastExtension = treatAsExtension;
            LastComparisons = comparisons;
            comparisons?.Add(new("value", RefKind.None, null, null, OverloadArgumentComparisonResult.Success, "checked"));
            score = Scores.GetValueOrDefault(method);
            expanded = false;
            return !Rejected.Contains(method);
        }
    }
}
