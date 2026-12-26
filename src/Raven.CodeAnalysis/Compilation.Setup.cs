using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface CompilationSetupServices : LocalMacroCompilationServices
{
    ISemanticDataLoader BeginSetup(Compilation compilation);
    SourceContainerServices InitializeBinders(Compilation compilation);
    void EnsureSourceTypesInitialized(Compilation compilation);
    void InitializePrograms(Compilation compilation, MacroRegistry registry);
}

public partial class Compilation
{
    private readonly object _setupLock = new();
    private SourceModuleSymbol? _sourceModule;
    private SourceNamespaceSymbol? _sourceGlobalNamespace;
    private bool _settingUp;
    private bool _setupComplete;

    internal SourceNamespaceSymbol SourceGlobalNamespace =>
        _sourceGlobalNamespace ?? throw new InvalidOperationException("The source namespace is unavailable before module creation.");

    internal bool IsSetupComplete => Volatile.Read(ref _setupComplete);

    internal void EnsureSetup(CompilationSetupServices services)
    {
        if (IsSetupComplete)
            return;

        lock (_setupLock)
        {
            // Only the owning thread can reenter this monitor during setup.
            if (_setupComplete || _settingUp)
                return;

            _settingUp = true;
            try
            {
                Setup(services);
                Volatile.Write(ref _setupComplete, true);
            }
            finally
            {
                if (!_setupComplete)
                {
                    // A retry starts a new metadata session. Discard the failed session before releasing the lock.
                    _metadataReferenceSymbols.Clear();
                    _semanticDataLoader = null;
                    _sourceModule = null;
                    _sourceGlobalNamespace = null;
                    _globalNamespace = null;
                    _errorSymbol = null;
                    _errorTypeSymbol = null;
                    _nullTypeSymbol = null;
                    _unitTypeSymbol = null;
                    _activeMacroReferences = default;
                    _macroRegistry = null;
                }

                _settingUp = false;
            }
        }
    }

    private void Setup(CompilationSetupServices services)
    {
        _semanticDataLoader = services.BeginSetup(this);
        foreach (var reference in _references)
            LoadReference(services, reference);

        var containers = services.InitializeBinders(this);
        var declarations = SyntaxTrees.Select(static tree => tree.GetRoot().GetReference()).ToArray();
        var assembly = new SourceAssemblySymbol(containers, AssemblyName, declarations);
        _sourceModule = new SourceModuleSymbol(AssemblyName, assembly, _metadataReferenceSymbols.Values, [], declarations);
        _sourceGlobalNamespace = (SourceNamespaceSymbol)_sourceModule.GlobalNamespace;
        _globalNamespace = null;

        _activeMacroReferences = GetActiveMacroReferences(InitializeLocalMacros(services));
        _macroRegistry = MacroRegistry.Create(_activeMacroReferences);
        services.InitializePrograms(this, _macroRegistry);
    }

    internal SourceModuleSymbol GetSourceModule(CompilationSetupServices services)
    {
        EnsureSetup(services);
        return _sourceModule ?? throw new InvalidOperationException("The source module is unavailable during reference import.");
    }

    internal AssemblySymbol? GetAssemblyOrModuleSymbol(CompilationSetupServices services, MetadataReference reference)
    {
        EnsureSetup(services);
        return LoadReference(services, reference);
    }

    private AssemblySymbol? LoadReference(CompilationSetupServices services, MetadataReference reference)
    {
        if (_metadataReferenceSymbols.TryGetValue(reference, out var symbol))
            return symbol;

        if (reference is CompilationReference source)
        {
            var module = source.Compilation.GetSourceModule(services);
            services.EnsureSourceTypesInitialized(source.Compilation);
            symbol = module.ContainingAssembly;
        }
        else
        {
            symbol = _semanticDataLoader?.LoadReference(reference);
        }

        return symbol is null ? null : _metadataReferenceSymbols.GetOrAdd(reference, symbol);
    }

    internal NamespaceSymbol GetGlobalNamespace(CompilationSetupServices services)
    {
        EnsureSetup(services);
        if (_sourceGlobalNamespace is null)
            return new MergedNamespaceSymbol(_metadataReferenceSymbols.Select(static pair => pair.Value.GlobalNamespace), null);

        return Volatile.Read(ref _globalNamespace) ?? LazyInitializer.EnsureInitialized(ref _globalNamespace,
            () => new MergedNamespaceSymbol(_metadataReferenceSymbols.Select(static pair => pair.Value.GlobalNamespace)
                .Prepend(SourceGlobalNamespace).OfType<NamespaceSymbol>(), null));
    }
}
