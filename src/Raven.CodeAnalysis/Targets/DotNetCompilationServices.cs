using System.Reflection;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Targets;

// Per-compilation composition. Metadata lifecycle and artifact emission have
// separate owners; platform policy remains in CompilationTarget.
internal sealed class DotNetCompilationServices
{
    private readonly DotNetMetadataServices _metadata;

    internal DotNetCompilationServices(IEnumerable<MetadataReference> references, MetadataImportOptions? importOptions,
        ReflectionTypeServices reflectionServices, DotNetEmissionServices emissionServices)
    {
        Emitter = new DotNetCompilationEmitter(emissionServices);
        _metadata = new(references, importOptions, reflectionServices);
    }

    internal ICompilationEmitter Emitter { get; }
    internal ReflectionTypeLoader ReflectionTypeLoader => _metadata.ReflectionTypeLoader;
    internal DotNetHostRuntime HostRuntime => _metadata.HostRuntime;
    internal Assembly CoreAssembly => _metadata.CoreAssembly!;
    internal Assembly RuntimeCoreAssembly => _metadata.RuntimeCoreAssembly!;
    internal Assembly EmitCoreAssembly => _metadata.EmitCoreAssembly!;

    internal bool HasCompilerPluginMarker(string path)
        => _metadata.HasCompilerPluginMarker(path);

    internal void AdoptMetadataReuseFrom(DotNetCompilationServices previous)
        => _metadata.AdoptMetadataReuseFrom(previous._metadata);

    internal void BeginSetup() => _metadata.BeginSetup();

    internal ISemanticDataLoader InitializeSemanticData() => _metadata.InitializeSemanticData();
}
