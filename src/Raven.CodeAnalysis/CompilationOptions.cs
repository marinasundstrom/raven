using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

public class CompilationOptions
{
    /// <summary>
    /// Creates .NET defaults using only supplied references. The core library is
    /// discovered from those references and used for both binding and emission.
    /// This preset does not select or resolve a target framework.
    /// </summary>
    public static CompilationOptions DotNet => new(OutputKind.ConsoleApplication,
        metadataImportOptions: new MetadataImportOptions());

    /// <summary>
    /// Creates the experimental neoCLR CLI bridge defaults using explicitly supplied
    /// NeoCLR.CoreProbe references. This does not select a native backend or Self support.
    /// </summary>
    public static CompilationOptions NeoCLR => Targets.NeoClrCliProfile.CreateOptions();

    /// <summary>Gets the platform whose loader, runtime contract and emitter are used together.</summary>
    public TargetPlatform TargetPlatform { get; }

    /// <summary>Changes platform selection without resolving references or changing contract options.</summary>
    public CompilationOptions WithTargetPlatform(TargetPlatform targetPlatform)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, targetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>Optional CLI marker contract for experimental native Self semantics.</summary>
    public RuntimeSelfTypeContract? RuntimeSelfTypeContract { get; }

    public CompilationOptions WithRuntimeSelfTypeContract(RuntimeSelfTypeContract? contract)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, contract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>Optional scoped-resource protocol and cleanup policy. Null preserves .NET disposal.</summary>
    public RuntimeDisposalContract? RuntimeDisposalContract { get; }

    public CompilationOptions WithRuntimeDisposalContract(RuntimeDisposalContract? contract)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, contract, RuntimeFailureContract);

    /// <summary>Optional explicit NeoCLR terminal namespace-function owner.</summary>
    public RuntimeFailureContract? RuntimeFailureContract { get; }

    public CompilationOptions WithRuntimeFailureContract(RuntimeFailureContract? contract)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, contract);

    internal bool UsesDiscoveredTargetCore => MetadataImportOptions is { CoreAssemblyName: null };

    public CompilationOptions()
        : this(OutputKind.ConsoleApplication)
    {
    }

    public CompilationOptions(
        OutputKind outputKind,
        ImmutableDictionary<string, ReportDiagnostic>? specificDiagnosticOptions = null,
        bool runAnalyzers = true,
        ImmutableHashSet<string>? disabledAnalyzers = null,
        PerformanceInstrumentation? performanceInstrumentation = null,
        ILoweringTraceSink? loweringTrace = null,
        AsyncInvestigationOptions? asyncInvestigation = null,
        IOverloadResolutionLogger? overloadResolutionLogger = null,
        bool embedCoreTypes = true,
        bool allowUnsafe = false,
        bool useRuntimeAsync = false,
        bool allowGlobalStatements = true,
        bool allowNamespaceMembers = true,
        bool allowNamespaceMemberImports = true,
        bool enableSuggestions = false,
        ReturnedValueHandlingMode? returnedValueHandlingMode = null,
        FrameworkProjectionMode frameworkProjectionMode = FrameworkProjectionMode.Standard,
        bool enableIsNotNullNarrowing = false,
        ImmutableDictionary<string, string>? externalConstantValues = null,
        ImmutableHashSet<string>? enabledAnalyzers = null,
        OptimizationLevel optimizationLevel = OptimizationLevel.Debug,
        bool synthesizeStructuralToString = true,
        ImmutableDictionary<string, bool>? generatedCodeOptions = null,
        MetadataImportOptions? metadataImportOptions = null,
        RuntimeIterationContract? runtimeIterationContract = null,
        RuntimePropagationContract? runtimePropagationContract = null,
        bool allowArrayCovariance = true,
        string? targetCoreAssemblyName = null,
        RuntimeUnitContract? runtimeUnitContract = null,
        bool allowNullableValueTypes = true,
        TargetPlatform targetPlatform = TargetPlatform.DotNet)
        : this(outputKind, specificDiagnosticOptions, runAnalyzers, disabledAnalyzers, performanceInstrumentation, loweringTrace, asyncInvestigation, overloadResolutionLogger, embedCoreTypes, allowUnsafe, useRuntimeAsync, allowGlobalStatements, allowNamespaceMembers, allowNamespaceMemberImports, enableSuggestions, returnedValueHandlingMode, frameworkProjectionMode, enableIsNotNullNarrowing, externalConstantValues, enabledAnalyzers, optimizationLevel, synthesizeStructuralToString, generatedCodeOptions, metadataImportOptions, runtimeIterationContract, runtimePropagationContract, allowArrayCovariance, targetCoreAssemblyName, runtimeUnitContract, runtimeTypeOfContract: null, allowNullableValueTypes: allowNullableValueTypes, targetPlatform: targetPlatform)
    {
    }

    private CompilationOptions(
        OutputKind outputKind,
        ImmutableDictionary<string, ReportDiagnostic>? specificDiagnosticOptions,
        bool runAnalyzers,
        ImmutableHashSet<string>? disabledAnalyzers,
        PerformanceInstrumentation? performanceInstrumentation,
        ILoweringTraceSink? loweringTrace,
        AsyncInvestigationOptions? asyncInvestigation,
        IOverloadResolutionLogger? overloadResolutionLogger,
        bool embedCoreTypes,
        bool allowUnsafe,
        bool useRuntimeAsync,
        bool allowGlobalStatements,
        bool allowNamespaceMembers,
        bool allowNamespaceMemberImports,
        bool enableSuggestions,
        ReturnedValueHandlingMode? returnedValueHandlingMode,
        FrameworkProjectionMode frameworkProjectionMode,
        bool enableIsNotNullNarrowing,
        ImmutableDictionary<string, string>? externalConstantValues,
        ImmutableHashSet<string>? enabledAnalyzers,
        OptimizationLevel optimizationLevel,
        bool synthesizeStructuralToString,
        ImmutableDictionary<string, bool>? generatedCodeOptions,
        MetadataImportOptions? metadataImportOptions,
        RuntimeIterationContract? runtimeIterationContract,
        RuntimePropagationContract? runtimePropagationContract,
        bool allowArrayCovariance,
        string? targetCoreAssemblyName,
        RuntimeUnitContract? runtimeUnitContract = null,
        RuntimeTypeOfContract? runtimeTypeOfContract = null,
        bool useUnicodeScalarChar = false, bool useGraphemeChar = false, bool captureAsyncExceptions = true, bool useHeapAsyncStateMachines = false, bool propagateAsyncCancellation = false, bool allowNullableValueTypes = true, TargetPlatform targetPlatform = TargetPlatform.DotNet, RuntimeSelfTypeContract? runtimeSelfTypeContract = null, RuntimeDisposalContract? runtimeDisposalContract = null, RuntimeFailureContract? runtimeFailureContract = null)
    {
        RuntimeSelfTypeContract = runtimeSelfTypeContract;
        RuntimeDisposalContract = runtimeDisposalContract;
        RuntimeFailureContract = runtimeFailureContract;
        TargetPlatform = targetPlatform;
        AllowNullableValueTypes = allowNullableValueTypes;
        PropagateAsyncCancellation = propagateAsyncCancellation;
        CaptureAsyncExceptions = captureAsyncExceptions;
        UseHeapAsyncStateMachines = useHeapAsyncStateMachines;
        UseUnicodeScalarChar = useUnicodeScalarChar;
        UseGraphemeChar = useGraphemeChar;
        TargetCoreAssemblyName = targetCoreAssemblyName;
        RuntimeUnitContract = runtimeUnitContract;
        RuntimeTypeOfContract = runtimeTypeOfContract;
        AllowArrayCovariance = allowArrayCovariance;
        MetadataImportOptions = metadataImportOptions;
        RuntimeIterationContract = runtimeIterationContract;
        RuntimePropagationContract = runtimePropagationContract;
        OutputKind = outputKind;
        SpecificDiagnosticOptions = specificDiagnosticOptions ?? ImmutableDictionary<string, ReportDiagnostic>.Empty;
        RunAnalyzers = runAnalyzers;
        DisabledAnalyzers = disabledAnalyzers ?? ImmutableHashSet<string>.Empty.WithComparer(StringComparer.OrdinalIgnoreCase);
        PerformanceInstrumentation = performanceInstrumentation ?? PerformanceInstrumentation.Disabled;
        LoweringTrace = loweringTrace;
        AsyncInvestigation = asyncInvestigation ?? AsyncInvestigationOptions.Disabled;
        OverloadResolutionLogger = overloadResolutionLogger;
        EmbedCoreTypes = embedCoreTypes;
        AllowUnsafe = allowUnsafe;
        UseRuntimeAsync = useRuntimeAsync;
        AllowGlobalStatements = allowGlobalStatements;
        AllowNamespaceMembers = allowNamespaceMembers;
        AllowNamespaceMemberImports = allowNamespaceMemberImports;
        EnableSuggestions = enableSuggestions;
        _returnedValueHandlingMode = returnedValueHandlingMode;
        FrameworkProjectionMode = frameworkProjectionMode;
        EnableIsNotNullNarrowing = enableIsNotNullNarrowing;
        ExternalConstantValues = externalConstantValues ?? ImmutableDictionary<string, string>.Empty;
        EnabledAnalyzers = enabledAnalyzers ?? ImmutableHashSet<string>.Empty.WithComparer(StringComparer.OrdinalIgnoreCase);
        OptimizationLevel = optimizationLevel;
        SynthesizeStructuralToString = synthesizeStructuralToString;
        GeneratedCodeOptions = generatedCodeOptions ?? ImmutableDictionary<string, bool>.Empty.WithComparers(StringComparer.OrdinalIgnoreCase);
    }

    /// <summary>
    /// Gets explicit-only metadata import settings, or null for the default host-assisted import.
    /// </summary>
    public MetadataImportOptions? MetadataImportOptions { get; }

    /// <summary>Whether source declarations may use nullable value types; reference annotations are independent.</summary>
    public bool AllowNullableValueTypes { get; }

    public CompilationOptions WithAllowNullableValueTypes(bool allowNullableValueTypes)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, allowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>Whether the target permits conversions between arrays of covariant reference elements.</summary>
    public bool AllowArrayCovariance { get; }

    public CompilationOptions WithAllowArrayCovariance(bool allow)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, allow, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>Gets the explicitly selected emission core; null preserves the normal emit policy.</summary>
    public RuntimeUnitContract? RuntimeUnitContract { get; }

    public CompilationOptions WithRuntimeUnitContract(RuntimeUnitContract? contract)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, contract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>Use scalar-valued Char for a runtime that implements this target contract.</summary>
    public bool UseUnicodeScalarChar { get; }

    public CompilationOptions WithUnicodeScalarChar(bool enabled)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, enabled, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>Use text-valued Char for a runtime implementing the grapheme contract.</summary>
    public bool UseGraphemeChar { get; }

    public CompilationOptions WithGraphemeChar(bool enabled)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, enabled, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>
    /// Whether compiler-generated async state machines capture exceptions into their builder.
    /// Disable only for an alternative target with terminal faults. This does not remove
    /// source exception handling or cleanup regions and does not change the task payload.
    /// </summary>
    public bool CaptureAsyncExceptions { get; }

    /// <summary>Provisional target policy: retain async state in a heap object.</summary>
    public bool UseHeapAsyncStateMachines { get; }

    /// <summary>Provisional target protocol: IsCancelled on awaiters and SetCancelled on builders.</summary>
    public bool PropagateAsyncCancellation { get; }

    public CompilationOptions WithAsyncCancellationPropagation(bool enabled)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, enabled, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public CompilationOptions WithHeapAsyncStateMachines(bool enabled)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, enabled, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public CompilationOptions WithAsyncExceptionCapture(bool enabled)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, enabled, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public RuntimeTypeOfContract? RuntimeTypeOfContract { get; }

    public CompilationOptions WithRuntimeTypeOfContract(RuntimeTypeOfContract? contract)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, contract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public string? TargetCoreAssemblyName { get; }

    public CompilationOptions WithTargetCoreAssemblyName(string? targetCoreAssemblyName,
        RuntimeUnitContract? runtimeUnitContract = null)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, targetCoreAssemblyName, runtimeUnitContract ?? RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public RuntimePropagationContract? RuntimePropagationContract { get; }

    public CompilationOptions WithRuntimePropagationContract(RuntimePropagationContract? contract)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, contract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public RuntimeIterationContract? RuntimeIterationContract { get; }

    public CompilationOptions WithRuntimeIterationContract(RuntimeIterationContract? contract)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, contract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);


    public CompilationOptions WithMetadataImportOptions(MetadataImportOptions? options)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, options, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public OutputKind OutputKind { get; }

    /// <summary>
    /// Creates options with the specified output kind.
    /// </summary>
    public CompilationOptions WithOutputKind(OutputKind outputKind)
        => new(outputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public ImmutableDictionary<string, ReportDiagnostic> SpecificDiagnosticOptions { get; }

    public bool RunAnalyzers { get; }

    public ImmutableHashSet<string> DisabledAnalyzers { get; }

    public ImmutableHashSet<string> EnabledAnalyzers { get; }

    internal ImmutableDictionary<string, bool> GeneratedCodeOptions { get; }

    internal CompilationOptions WithGeneratedCodeOptions(ImmutableDictionary<string, bool> options)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, options, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>
    /// Gets the optimization policy used when lowering and emitting code.
    /// </summary>
    public OptimizationLevel OptimizationLevel { get; }

    /// <summary>
    /// Gets whether records and unions synthesize reflection-based <c>ToString</c>
    /// overrides. Restricted target frameworks can inherit the runtime default.
    /// </summary>
    public bool SynthesizeStructuralToString { get; }

    public CompilationOptions WithSynthesizeStructuralToString(bool enabled)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, enabled, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>
    /// Creates options with the specified optimization policy.
    /// </summary>
    public CompilationOptions WithOptimizationLevel(OptimizationLevel optimizationLevel)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, optimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public CompilationOptions WithSpecificDiagnosticOptions(IDictionary<string, ReportDiagnostic> options)
        => new(OutputKind, SpecificDiagnosticOptions.SetItems(options), RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public CompilationOptions WithExactSpecificDiagnosticOptions(ImmutableDictionary<string, ReportDiagnostic> options)
        => new(OutputKind, options, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public CompilationOptions WithSpecificDiagnosticOption(string diagnosticId, ReportDiagnostic option)
        => new(OutputKind, SpecificDiagnosticOptions.SetItem(diagnosticId, option), RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public CompilationOptions WithRunAnalyzers(bool runAnalyzers)
        => new(OutputKind, SpecificDiagnosticOptions, runAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public CompilationOptions WithDisabledAnalyzers(IEnumerable<string> disabledAnalyzers)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, AnalyzerOptionUtilities.ParseAnalyzerNameSet(disabledAnalyzers), PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public CompilationOptions WithEnabledAnalyzers(IEnumerable<string> enabledAnalyzers)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, AnalyzerOptionUtilities.ParseAnalyzerNameSet(enabledAnalyzers), OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public PerformanceInstrumentation PerformanceInstrumentation { get; }

    public CompilationOptions WithPerformanceInstrumentation(PerformanceInstrumentation? instrumentation)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, instrumentation ?? PerformanceInstrumentation.Disabled, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public ILoweringTraceSink? LoweringTrace { get; }

    public CompilationOptions WithLoweringTrace(ILoweringTraceSink? loweringTrace)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, loweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public AsyncInvestigationOptions AsyncInvestigation { get; }

    public CompilationOptions WithAsyncInvestigation(AsyncInvestigationOptions? asyncInvestigation)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, asyncInvestigation ?? AsyncInvestigationOptions.Disabled, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public IOverloadResolutionLogger? OverloadResolutionLogger { get; }

    public CompilationOptions WithOverloadResolutionLogger(IOverloadResolutionLogger? overloadResolutionLogger)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, overloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public bool EmbedCoreTypes { get; }

    public CompilationOptions WithEmbedCoreTypes(bool embedCoreTypes)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, embedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public bool AllowUnsafe { get; }

    public CompilationOptions WithAllowUnsafe(bool allowUnsafe)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, allowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public bool UseRuntimeAsync { get; }

    public CompilationOptions WithRuntimeAsync(bool useRuntimeAsync)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, useRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public bool AllowGlobalStatements { get; }

    public CompilationOptions WithAllowGlobalStatements(bool allowGlobalStatements)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, allowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public bool AllowNamespaceMembers { get; }

    public CompilationOptions WithAllowNamespaceMembers(bool allowNamespaceMembers)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, allowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public bool AllowNamespaceMemberImports { get; }

    public CompilationOptions WithAllowNamespaceMemberImports(bool allowNamespaceMemberImports)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, allowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public bool EnableSuggestions { get; }

    public CompilationOptions WithEnableSuggestions(bool enableSuggestions)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, enableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    private readonly ReturnedValueHandlingMode? _returnedValueHandlingMode;

    public ReturnedValueHandlingMode ReturnedValueHandlingMode => _returnedValueHandlingMode ?? ReturnedValueHandlingMode.Off;

    public bool ReturnedValueHandlingModeConfigured => _returnedValueHandlingMode.HasValue;

    public CompilationOptions WithReturnedValueHandlingMode(ReturnedValueHandlingMode mode)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, mode, FrameworkProjectionMode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public FrameworkProjectionMode FrameworkProjectionMode { get; }

    public CompilationOptions WithFrameworkProjectionMode(FrameworkProjectionMode mode)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, mode, EnableIsNotNullNarrowing, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    /// <summary>
    /// Gets whether direct <c>value is not null</c> checks narrow the value in
    /// the true branch. This compatibility feature is disabled by default and
    /// is intended primarily for consuming null-oriented interop contracts.
    /// </summary>
    public bool EnableIsNotNullNarrowing { get; }

    public CompilationOptions WithEnableIsNotNullNarrowing(bool enabled)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, enabled, ExternalConstantValues, EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);

    public ImmutableDictionary<string, string> ExternalConstantValues { get; }

    public CompilationOptions WithExternalConstantValues(IEnumerable<KeyValuePair<string, string>> values)
        => new(OutputKind, SpecificDiagnosticOptions, RunAnalyzers, DisabledAnalyzers, PerformanceInstrumentation, LoweringTrace, AsyncInvestigation, OverloadResolutionLogger, EmbedCoreTypes, AllowUnsafe, UseRuntimeAsync, AllowGlobalStatements, AllowNamespaceMembers, AllowNamespaceMemberImports, EnableSuggestions, _returnedValueHandlingMode, FrameworkProjectionMode, EnableIsNotNullNarrowing, values.ToImmutableDictionary(StringComparer.Ordinal), EnabledAnalyzers, OptimizationLevel, SynthesizeStructuralToString, GeneratedCodeOptions, MetadataImportOptions, RuntimeIterationContract, RuntimePropagationContract, AllowArrayCovariance, TargetCoreAssemblyName, RuntimeUnitContract, RuntimeTypeOfContract, UseUnicodeScalarChar, UseGraphemeChar, CaptureAsyncExceptions, UseHeapAsyncStateMachines, PropagateAsyncCancellation, AllowNullableValueTypes, TargetPlatform, RuntimeSelfTypeContract, RuntimeDisposalContract, RuntimeFailureContract);
}

public enum FrameworkProjectionMode
{
    None,
    Standard,
}

/// <summary>
/// Specifies whether compilation favors source-level debugging or optimized output.
/// </summary>
public enum OptimizationLevel
{
    Debug,
    Release,
}
