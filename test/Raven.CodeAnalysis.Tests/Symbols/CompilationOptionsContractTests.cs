using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests.Symbols;

public sealed class CompilationOptionsContractTests
{
    [Fact]
    [Trait("Target", "Shared")]
    public void CoreSelectionHonorsExplicitUnitAndPreservesItWhenOmitted()
    {
        var originalUnit = new RuntimeUnitContract("Original", "Unit");
        var replacement = new RuntimeUnitContract("Replacement", "Unit");
        var original = new CompilationOptions().WithRuntimeUnitContract(originalUnit);
        var changed = original.WithTargetCoreAssemblyName("Core", replacement);
        Assert.Same(replacement, changed.RuntimeUnitContract);
        Assert.Same(originalUnit, original.RuntimeUnitContract);
        Assert.Equal("Core", changed.TargetCoreAssemblyName);
        Assert.Same(replacement, changed.WithTargetCoreAssemblyName("Next").RuntimeUnitContract);
        Assert.Same(replacement, changed.WithTargetCoreAssemblyName(null).RuntimeUnitContract);
        Assert.Null(changed.WithRuntimeUnitContract(null).RuntimeUnitContract);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DefaultsRemainDotNetAndExplicitReferencePresetDiscoversCore()
    {
        var plain = new CompilationOptions();
        Assert.Equal(TargetPlatform.DotNet, plain.TargetPlatform);
        Assert.Equal(OutputKind.ConsoleApplication, plain.OutputKind);
        Assert.Equal(OptimizationLevel.Debug, plain.OptimizationLevel);
        Assert.Equal(FrameworkProjectionMode.Standard, plain.FrameworkProjectionMode);
        Assert.True(plain.AllowArrayCovariance);
        Assert.True(plain.AllowNullableValueTypes);
        Assert.True(plain.CaptureAsyncExceptions);
        Assert.False(plain.UseHeapAsyncStateMachines);
        Assert.False(plain.UseGraphemeChar);
        Assert.False(plain.ReturnedValueHandlingModeConfigured);
        Assert.Equal(ReturnedValueHandlingMode.Off, plain.ReturnedValueHandlingMode);
        Assert.Null(plain.MetadataImportOptions);
        Assert.Same(PerformanceInstrumentation.Disabled, plain.PerformanceInstrumentation);
        var preset = CompilationOptions.DotNet;
        Assert.Equal(TargetPlatform.DotNet, preset.TargetPlatform);
        Assert.NotNull(preset.MetadataImportOptions);
        Assert.Null(preset.MetadataImportOptions.CoreAssemblyName);
        Assert.True(preset.UsesDiscoveredTargetCore);
        Assert.NotSame(preset, CompilationOptions.DotNet);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrPresetRetainsExplicitBridgeContracts()
    {
        var options = CompilationOptions.NeoCLR;
        Assert.Equal(TargetPlatform.NeoCLR, options.TargetPlatform);
        Assert.Equal("NeoCLR.CoreProbe", options.TargetCoreAssemblyName);
        Assert.Equal(options.TargetCoreAssemblyName, options.MetadataImportOptions!.CoreAssemblyName);
        Assert.False(options.MetadataImportOptions.UseNativeMetadata);
        Assert.False(options.AllowArrayCovariance);
        Assert.False(options.AllowNullableValueTypes);
        Assert.False(options.CaptureAsyncExceptions);
        Assert.True(options.UseGraphemeChar);
        Assert.True(options.UseHeapAsyncStateMachines);
        Assert.True(options.PropagateAsyncCancellation);
        Assert.Equal(FrameworkProjectionMode.None, options.FrameworkProjectionMode);
        Assert.Equal("System.Void", options.RuntimeUnitContract!.TypeName);
        Assert.False(options.RuntimeUnitContract.MapClrVoidToUnit);
        Assert.Equal("System.Array`1", options.RuntimeIterationContract!.ArrayShapeTypeName);
        Assert.NotNull(options.RuntimePropagationContract);
        Assert.NotNull(options.RuntimeTypeOfContract);
        Assert.False(options.RuntimeDisposalContract!.UseExceptionHandling);
        Assert.Null(NeoClrCliProfile.GetConfigurationError(options));
        Assert.NotNull(NeoClrCliProfile.GetConfigurationError(options.WithTargetCoreAssemblyName("Other")));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NativeMetadataConfigurationKeepsOwnedUnitRequirement()
    {
        var options = CompilationOptions.NeoCLR
            .WithMetadataImportOptions(new MetadataImportOptions("Native.Core").WithNativeMetadata())
            .WithTargetCoreAssemblyName("Native.Core")
            .WithRuntimeUnitContract(new RuntimeUnitContract("Native.Unit", "System.Void"));
        Assert.Null(NeoClrCliProfile.GetConfigurationError(options));
        Assert.NotNull(NeoClrCliProfile.GetConfigurationError(options.WithRuntimeUnitContract(null)));
        Assert.NotNull(NeoClrCliProfile.GetConfigurationError(options.WithRuntimeUnitContract(new RuntimeUnitContract("Native.Unit", "Wrong"))));
    }

    public static IEnumerable<object[]> BooleanCopies()
    {
        foreach (var pair in new[] {
            ("WithAllowNullableValueTypes", "AllowNullableValueTypes"), ("WithAllowArrayCovariance", "AllowArrayCovariance"),
            ("WithUnicodeScalarChar", "UseUnicodeScalarChar"), ("WithGraphemeChar", "UseGraphemeChar"),
            ("WithAsyncCancellationPropagation", "PropagateAsyncCancellation"), ("WithHeapAsyncStateMachines", "UseHeapAsyncStateMachines"),
            ("WithAsyncExceptionCapture", "CaptureAsyncExceptions"), ("WithSynthesizeStructuralToString", "SynthesizeStructuralToString"),
            ("WithRunAnalyzers", "RunAnalyzers"), ("WithEmbedCoreTypes", "EmbedCoreTypes"), ("WithAllowUnsafe", "AllowUnsafe"),
            ("WithRuntimeAsync", "UseRuntimeAsync"), ("WithAllowGlobalStatements", "AllowGlobalStatements"),
            ("WithAllowNamespaceMembers", "AllowNamespaceMembers"), ("WithAllowNamespaceMemberImports", "AllowNamespaceMemberImports"),
            ("WithEnableSuggestions", "EnableSuggestions"), ("WithEnableIsNotNullNarrowing", "EnableIsNotNullNarrowing") })
            yield return [pair.Item1, pair.Item2];
    }

    [Theory]
    [MemberData(nameof(BooleanCopies))]
    [Trait("Target", "Shared")]
    public void BooleanCopyChangesOnlyRequestedProperty(string methodName, string propertyName)
    {
        var original = CompilationOptions.NeoCLR
            .WithRuntimeFailureContract(new RuntimeFailureContract("Failure"))
            .WithRuntimeSelfTypeContract(new RuntimeSelfTypeContract("Self", "Marker"))
            .WithReturnedValueHandlingMode(ReturnedValueHandlingMode.Full)
            .WithSpecificDiagnosticOption("TEST", ReportDiagnostic.Warn)
            .WithPerformanceInstrumentation(new PerformanceInstrumentation());
        var property = typeof(CompilationOptions).GetProperty(propertyName)!;
        var before = (bool)property.GetValue(original)!;
        var copy = (CompilationOptions)typeof(CompilationOptions).GetMethod(methodName)!.Invoke(original, [!before])!;
        Assert.NotSame(original, copy);
        foreach (var candidate in typeof(CompilationOptions).GetProperties(BindingFlags.Instance | BindingFlags.Public))
            Assert.Equal(candidate.Name == propertyName ? !before : candidate.GetValue(original), candidate.GetValue(copy));
        Assert.Equal(before, property.GetValue(original));
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void DiagnosticAndAnalyzerCollectionsRetainCopyAndComparerRules()
    {
        var original = new CompilationOptions().WithSpecificDiagnosticOption("One", ReportDiagnostic.Warn);
        var merged = original.WithSpecificDiagnosticOptions(new Dictionary<string, ReportDiagnostic> { ["Two"] = ReportDiagnostic.Error });
        Assert.Equal(2, merged.SpecificDiagnosticOptions.Count);
        Assert.Single(original.SpecificDiagnosticOptions);
        var exact = merged.WithExactSpecificDiagnosticOptions(ImmutableDictionary<string, ReportDiagnostic>.Empty);
        Assert.Empty(exact.SpecificDiagnosticOptions);
        var options = merged.WithDisabledAnalyzers(["Example"]).WithEnabledAnalyzers(["Another"]);
        Assert.Contains("example", options.DisabledAnalyzers);
        Assert.Contains("ANOTHER", options.EnabledAnalyzers);
        Assert.Empty(original.DisabledAnalyzers);
        Assert.Equal("value", options.WithExternalConstantValues(new Dictionary<string, string> { ["Name"] = "value" }).ExternalConstantValues["Name"]);
        Assert.False(options.WithExternalConstantValues(new Dictionary<string, string> { ["Name"] = "value" }).ExternalConstantValues.ContainsKey("name"));
    }
}
