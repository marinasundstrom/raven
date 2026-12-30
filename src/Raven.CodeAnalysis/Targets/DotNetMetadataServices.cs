using System.Reflection;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Targets;

// Per-compilation metadata lifecycle, independent of artifact emission. Target
// selection remains with CompilationTarget; reflection policy comes from services.
internal sealed class DotNetMetadataServices
{
    private readonly IEnumerable<MetadataReference> _references;
    private readonly MetadataImportOptions? _importOptions;
    private readonly Lazy<ReflectionTypeLoader> _reflectionTypeLoader;
    private DotNetMetadataSession? _metadataSession;
    private DotNetMetadataSession? _previousMetadataSessionForReuse;

    internal DotNetMetadataServices(IEnumerable<MetadataReference> references, MetadataImportOptions? importOptions, ReflectionTypeServices services)
    {
        _references = references;
        _importOptions = importOptions;
        // Construction and projector access must not enumerate references or bind.
        _reflectionTypeLoader = new(() => new ReflectionTypeLoader(services, type => _metadataSession?.ReadInterfaces(type) ?? default));
    }

    internal ReflectionTypeLoader ReflectionTypeLoader => _reflectionTypeLoader.Value;
    internal DotNetHostRuntime HostRuntime { get; } = new();
    internal Assembly? CoreAssembly { get; private set; }
    internal Assembly? RuntimeCoreAssembly { get; private set; }
    internal Assembly? EmitCoreAssembly { get; private set; }

    internal bool HasCompilerPluginMarker(string path)
        => _metadataSession?.HasCompilerPluginMarker(path) ?? MacroAssemblyMetadata.HasCompilerPluginMarker(path);

    internal void AdoptMetadataReuseFrom(DotNetMetadataServices previous)
    {
        // Retain only compilation-independent metadata, never the previous owner.
        _previousMetadataSessionForReuse = previous._metadataSession;
    }

    internal void BeginSetup()
    {
        RuntimeCoreAssembly = HostRuntime.RuntimeCoreAssembly;
        EmitCoreAssembly = RuntimeCoreAssembly;
    }

    internal ISemanticDataLoader InitializeSemanticData()
    {
        _metadataSession = DotNetSemanticDataLoader.OpenSession(
            _references, _importOptions, HostRuntime, _previousMetadataSessionForReuse);
        _previousMetadataSessionForReuse = null;
        CoreAssembly = _metadataSession.CoreAssembly;
        EmitCoreAssembly = HostRuntime.ResolveEmitCoreAssembly() ?? RuntimeCoreAssembly;
        HostRuntime.RegisterRuntimeAssembly(CoreAssembly, RuntimeCoreAssembly!.Location);
        return new DotNetSemanticDataLoader(_metadataSession, ReflectionTypeLoader, HostRuntime);
    }
}
