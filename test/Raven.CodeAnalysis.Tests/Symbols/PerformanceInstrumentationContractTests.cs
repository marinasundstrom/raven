#define RAVEN_INSTRUMENTATION
using System.Diagnostics;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class PerformanceInstrumentationContractTests
{
    [Fact]
    public void DisabledInstrumentationRemainsEmptyAndDoesNotReadNodes()
    {
        var counters = PerformanceInstrumentation.Disabled;
        Assert.Same(counters, PerformanceInstrumentation.Disabled);
        counters.BinderReentry.RecordInvocation(null!);
        counters.BinderReentry.RecordCacheHit(null!);
        counters.BinderReentry.RecordBindExecution(null!);
        counters.DiagnosticBinding.RecordCall(true);
        counters.DiagnosticBinding.RecordDeclarationTicks(99);
        counters.SemanticQuery.RecordSymbolInfoQuery();
        counters.LambdaReplay.RecordReplayAttempt();
        counters.Macros.RecordAttachedExpansionInvocation();
        counters.Setup.RecordSemanticModelCreated();
        counters.FunctionExpressionParameters.RecordFastAttempt();
        counters.FunctionExpressionParameters.EndQuery(123);
        Assert.Equal(0, counters.FunctionExpressionParameters.BeginQuery());
        Assert.Equal(default, counters.BinderReentry.CaptureSnapshot());
        Assert.Equal(default, counters.DiagnosticBinding.CaptureSnapshot());
        Assert.Equal(default, counters.SemanticQuery.CaptureSnapshot());
        Assert.Equal(default, counters.FunctionExpressionParameters.CaptureSnapshot());
        Assert.Equal(default, counters.Setup.CaptureSnapshot());
        Assert.Equal(0, counters.LambdaReplay.ReplayAttempts);
        Assert.Equal(0, counters.Macros.AttachedExpansionInvocations);
    }

    [Fact]
    public void DiagnosticCountersSeparateCallsAndAccumulateTicks()
    {
        var counters = new PerformanceInstrumentation().DiagnosticBinding;
        var before = counters.CaptureSnapshot();
        counters.RecordCall(false);
        counters.RecordCall(true);
        counters.RecordTransferredDocumentHit();
        counters.RecordIncrementalPass();
        counters.RecordFullPass();
        counters.RecordDeclarationTicks(3);
        counters.RecordDeclarationTicks(4);
        counters.RecordBinderSelectionTicks(2);
        counters.RecordClearTicks(3);
        counters.RecordTraverseTicks(4);
        counters.RecordDocumentationTicks(5);
        counters.RecordCollectTicks(6);
        counters.RecordMaterializeTicks(7);
        counters.RecordStoreDescriptorTicks(8);
        var expected = new DiagnosticBindingInstrumentation.Snapshot(2, 1, 1, 1, 1, 1, 7, 2, 3, 4, 5, 6, 7, 8);
        var delta = DiagnosticBindingInstrumentation.Subtract(counters.CaptureSnapshot(), before);
        Assert.Equal(expected, delta);
        Assert.True(expected == delta);
        Assert.Equal(expected.GetHashCode(), delta.GetHashCode());
        Assert.Contains("documentCalls=1", DiagnosticBindingInstrumentation.FormatDelta(delta));
    }

    [Fact]
    public void SemanticQueryCountersAndDeltasPreserveEachLane()
    {
        var counters = new PerformanceInstrumentation().SemanticQuery;
        var before = counters.CaptureSnapshot();
        counters.RecordSymbolInfoQuery();
        counters.RecordSymbolInfoCacheHit();
        counters.RecordSymbolInfoBoundCacheHit();
        counters.RecordSymbolInfoBinderFallback();
        counters.RecordSymbolInfoOperationFallback();
        counters.RecordTypeInfoQuery();
        counters.RecordTypeInfoSymbolHit();
        counters.RecordTypeInfoBoundFallback();
        counters.RecordTypeInfoDiagnosticFallback();
        counters.RecordBoundNodeQuery();
        counters.RecordBoundNodeCacheHit();
        counters.RecordBoundNodeContextualCacheHit();
        counters.RecordBoundNodeBindFallback();
        counters.RecordBoundNodeLoweredCacheHit();
        counters.RecordBoundNodeLoweredFallback();
        var delta = SemanticQueryInstrumentation.Subtract(counters.CaptureSnapshot(), before);
        Assert.Equal(new SemanticQueryInstrumentation.Snapshot(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1), delta);
        Assert.NotEmpty(SemanticQueryInstrumentation.FormatDelta(delta));
    }

    [Fact]
    public void LambdaReplayCountersKeepConcurrentUpdates()
    {
        var counters = new PerformanceInstrumentation().LambdaReplay;
        Parallel.For(0, 1000, _ =>
        {
            counters.RecordReplayAttempt();
            counters.RecordReplaySuccess();
            counters.RecordReplayFailure();
            counters.RecordCacheHit();
            counters.RecordCacheMiss();
            counters.RecordBindingInvocation();
            counters.RecordBindingSuccess();
            counters.RecordBindingFailure();
        });
        Assert.Equal(new long[] { 1000, 1000, 1000, 1000, 1000, 1000, 1000, 1000 },
            new[] { counters.ReplayAttempts, counters.ReplaySuccesses, counters.ReplayFailures,
                counters.CacheHits, counters.CacheMisses, counters.BindingInvocations,
                counters.BindingSuccesses, counters.BindingFailures });
    }

    [Fact]
    public void FunctionParameterTimingAndHitCountersRemainIndependent()
    {
        var counters = new PerformanceInstrumentation().FunctionExpressionParameters;
        counters.EndQuery(0);
        Assert.Equal(default, counters.CaptureSnapshot());
        var start = counters.BeginQuery();
        counters.RecordFastAttempt();
        counters.RecordFastBoundCacheHit();
        counters.RecordFastSymbolCacheHit();
        counters.RecordFastDelegateHit();
        counters.RecordContextualHit();
        counters.RecordDirectBoundHit();
        counters.RecordSymbolFallbackHit();
        counters.RecordMiss();
        counters.EndQuery(start);
        var snapshot = counters.CaptureSnapshot();
        Assert.Equal(1, snapshot.Queries);
        Assert.True(snapshot.TotalTicks >= 0);
        Assert.Equal(new FunctionExpressionParameterInstrumentation.Snapshot(1, 1, 1, 1, 1, 1, 1, 1, 1, snapshot.TotalTicks), snapshot);
        Assert.Equal(snapshot, FunctionExpressionParameterInstrumentation.Subtract(snapshot, default));
        Assert.Contains("lambdaParam=1", FunctionExpressionParameterInstrumentation.FormatDelta(snapshot));
    }

    [Fact]
    public void BinderKeysTrackEquivalentLocationsAndResetAllCounts()
    {
        var counters = new PerformanceInstrumentation().BinderReentry;
        var first = SyntaxTree.ParseText("class C { }", path: "one.rvn").GetRoot();
        var equivalent = SyntaxTree.ParseText("class C { }", path: "one.rvn").GetRoot();
        var other = SyntaxTree.ParseText("class C { }", path: "two.rvn").GetRoot();
        counters.RecordInvocation(first);
        counters.RecordInvocation(equivalent);
        counters.RecordInvocation(other);
        counters.RecordCacheHit(first);
        counters.RecordBindExecution(first);
        counters.RecordBindExecution(equivalent);
        Assert.Equal(new BinderReentryInstrumentation.Snapshot(3, 1, 1, 2), counters.CaptureSnapshot());
        Assert.Equal(2, counters.GetBindExecutionCount(equivalent));
        Assert.Equal(0, counters.GetBindExecutionCount(other));
        Assert.Contains("one.rvn", counters.GetSummary());
        Assert.Contains("repeated=1", BinderReentryInstrumentation.FormatDelta(counters.CaptureSnapshot()));
        Assert.Equal(counters.CaptureSnapshot(), BinderReentryInstrumentation.Subtract(counters.CaptureSnapshot(), default));
        counters.Reset();
        Assert.Equal(default, counters.CaptureSnapshot());
        Assert.Equal(0, counters.GetBindExecutionCount(first));
        Assert.DoesNotContain("one.rvn", counters.GetSummary());
    }

    [Fact]
    public void MacroCountersIgnoreNegativeUpdateCountsAndReset()
    {
        var counters = new PerformanceInstrumentation().Macros;
        counters.RecordAttachedExpansionInvocation();
        counters.RecordFreestandingExpansionInvocation();
        counters.RecordShadowOutputCacheHit();
        counters.RecordShadowOutputCacheMiss();
        counters.RecordConsumerRefreshRun(3);
        counters.RecordConsumerRefreshRun(-2);
        counters.RecordLocalPartitionCompilation();
        counters.RecordLocalPartitionReuse();
        Assert.Equal(new long[] { 1, 1, 1, 1, 2, 3, 1, 1 }, new[] {
            counters.AttachedExpansionInvocations, counters.FreestandingExpansionInvocations,
            counters.ShadowOutputCacheHits, counters.ShadowOutputCacheMisses,
            counters.ConsumerRefreshRuns, counters.ConsumerRefreshProjectUpdates,
            counters.LocalPartitionCompilations, counters.LocalPartitionReuses });
        Assert.Contains("Consumer refresh project updates: 3", counters.GetSummary());
        counters.Reset();
        Assert.Equal(0, counters.ConsumerRefreshRuns);
        Assert.Equal(0, counters.AttachedExpansionInvocations);
        Assert.Equal(0, counters.LocalPartitionReuses);
    }

    [Fact]
    public void SetupCountersSnapshotAndResetWithoutSharingOwners()
    {
        var owner = new PerformanceInstrumentation();
        var counters = owner.Setup;
        counters.RecordEnsureSemanticModelsCreatedCall();
        counters.RecordSemanticModelCreated();
        counters.RecordEnsureSourceDeclarationsDeclaredCall();
        counters.RecordEnsureSourceDeclarationsCompleteCall();
        counters.RecordEnsureDeclarationsCall();
        counters.RecordDeclarationPass();
        counters.RecordEnsureRootBinderCreatedCall();
        counters.RecordRootBinderCreated();
        var expected = new CompilerSetupInstrumentation.Snapshot(1, 1, 1, 1, 1, 1, 1, 1);
        Assert.Equal(expected, counters.CaptureSnapshot());
        Assert.Equal(expected, CompilerSetupInstrumentation.Subtract(expected, default));
        Assert.Contains("rootBindersCreated=1", CompilerSetupInstrumentation.FormatDelta(expected));
        Assert.Contains("Root binders created: 1", counters.GetSummary());
        Assert.Equal(default, new PerformanceInstrumentation().Setup.CaptureSnapshot());
        counters.Reset();
        Assert.Equal(default, counters.CaptureSnapshot());
    }

    [Fact]
    public void ConditionalRecorderMetadataIsPreserved()
    {
        var method = typeof(LambdaReplayInstrumentation).GetMethod("RecordReplayAttempt", BindingFlags.Instance | BindingFlags.NonPublic)!;
        Assert.Equal("RAVEN_INSTRUMENTATION", Assert.Single(method.GetCustomAttributes<ConditionalAttribute>()).ConditionString);
        Assert.NotNull(typeof(DiagnosticBindingInstrumentation.Snapshot).GetCustomAttribute<System.Runtime.CompilerServices.IsReadOnlyAttribute>());
    }
}
