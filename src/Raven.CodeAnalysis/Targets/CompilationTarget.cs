using System;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Targets;

// Selects target policy and semantic inputs independently of compiler-host services.
// Existing reflection-facing APIs remain compatibility accessors, not native metadata.
internal sealed class CompilationTarget
{
    private readonly CompilationTargetServices _services;
    private readonly DotNetCompilationServices _dotNet;
    private readonly bool _usesNativeMetadata;

    internal CompilationTarget(CompilationTargetServices services)
    {
        _services = services;
        RuntimeContract = services.Options.TargetPlatform == TargetPlatform.NeoCLR
            ? new NeoClrCliRuntimeContract(services.Options)
            : new DotNetRuntimeContract(services.Options);
        _dotNet = new DotNetCompilationServices(services.References, services.Options.MetadataImportOptions,
            services.ReflectionServices, services.CreateEmissionServices());
        _usesNativeMetadata = services.Options.MetadataImportOptions?.UseNativeMetadata == true;
    }

    internal ICompilationEmitter Emitter => _dotNet.Emitter;
    internal ReflectionTypeLoader ReflectionTypeLoader => _dotNet.ReflectionTypeLoader;
    internal CliRuntimeContract RuntimeContract { get; }
    internal DotNetHostRuntime HostRuntime => _dotNet.HostRuntime;

    private DotNetCompilationServices InitializedDotNet
    {
        get
        {
            _services.EnsureSetup();
            return _dotNet;
        }
    }

    internal Assembly CoreAssembly => _usesNativeMetadata
        ? throw new InvalidOperationException("Native metadata mode has no reflection core assembly; use semantic assembly symbols.")
        : InitializedDotNet.CoreAssembly;
    internal Assembly RuntimeCoreAssembly => InitializedDotNet.RuntimeCoreAssembly;
    internal Assembly EmitCoreAssembly => InitializedDotNet.EmitCoreAssembly;

    internal bool HasCompilerPluginMarker(string path)
        => _dotNet.HasCompilerPluginMarker(path);

    internal void AdoptMetadataReuseFrom(CompilationTarget previous)
    {
        // Native semantic import has no .NET metadata session to reuse.
        if (!_usesNativeMetadata)
            _dotNet.AdoptMetadataReuseFrom(previous._dotNet);
    }

    internal void BeginSetup() => _dotNet.BeginSetup();

    private bool IsNativeSemanticInput(MetadataReference reference)
    {
        if (reference is ISemanticMetadataReference)
            return true;
        if (reference is not CompilationReference source)
            return false;
        var options = source.Compilation.Options;
        return options.TargetPlatform == TargetPlatform.NeoCLR &&
            options.MetadataImportOptions?.UseNativeMetadata == true &&
            options.MetadataImportOptions.CoreAssemblyName == _services.Options.MetadataImportOptions?.CoreAssemblyName;
    }

    internal ISemanticDataLoader InitializeSemanticData()
    {
        if (_usesNativeMetadata)
        {
            if (_services.Options.TargetPlatform != TargetPlatform.NeoCLR ||
                _services.References.Any(reference => !IsNativeSemanticInput(reference)))
                throw new TargetInitializationException("native metadata mode requires the NeoCLR target and semantic references exclusively");
            return new NativeSemanticDataLoader(_services.Owner);
        }
        return new CompositeSemanticDataLoader(_services.Owner, _dotNet.InitializeSemanticData());
    }

    internal Diagnostic? GetConfigurationDiagnostic()
        => _services.Options.TargetPlatform is not (TargetPlatform.DotNet or TargetPlatform.NeoCLR)
            ? TargetDiagnostics.UnsupportedPlatform(_services.Options.TargetPlatform)
            : TargetDiagnostics.InvalidConfiguration(RuntimeContract.GetConfigurationError() ??
                _services.References.OfType<ISemanticMetadataReference>().Select(r => r.Validate(_services.Owner)).FirstOrDefault(error => error is not null));

    internal Diagnostic? GetResolvedConfigurationDiagnostic()
        => TargetDiagnostics.InvalidConfiguration(RuntimeContract.GetResolvedConfigurationError(_services.RuntimeServices, _usesNativeMetadata
            ? _services.Options.MetadataImportOptions.CoreAssemblyName : CoreAssembly.GetName().Name));
}
