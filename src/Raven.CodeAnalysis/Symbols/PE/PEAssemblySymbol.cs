using System;
using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PEAssemblySymbol : PESymbol, ImportedAssemblySymbol, ReflectionAssemblySymbol
{
    private readonly Assembly _assembly;
    private readonly Lazy<PEMetadataAssemblyState> _metadataState;
    private PEModuleSymbol[] _modules = [];
    private NamespaceSymbol? _globalNamespace;

    public PEAssemblySymbol(Assembly assembly, Location[] locations, string? assemblyPath = null)
        : base(null, null, null, locations)
    {
        _assembly = assembly;
        _metadataState = PEMetadataAssemblyState.GetLazyState(assembly);
        AssemblyPath = assemblyPath;
    }

    internal string? AssemblyPath { get; private set; }

    string? ReflectionAssemblySymbol.AssemblyPath => AssemblyPath;

    internal void SetAssemblyPath(string? assemblyPath)
    {
        if (!string.IsNullOrWhiteSpace(assemblyPath))
            AssemblyPath = assemblyPath;
    }

    public void AddModules(params PEModuleSymbol?[] modules)
    {
        // Filter out invalid or null modules
        _modules = modules
            .OfType<PEModuleSymbol>()
            .Where(m => m.GlobalNamespace != null)
            .ToArray();
        _globalNamespace = null;
    }

    public override SymbolKind Kind => SymbolKind.Assembly;

    public override string Name => _assembly.GetName().Name!;

    public string FullName => _assembly.GetName().FullName;

    internal AssemblyName AccessIdentity => _assembly.GetName();

    private ImmutableArray<string>? _friendAssemblyNames;

    internal ImmutableArray<string> FriendAssemblyNames => _friendAssemblyNames ??= ReadFriendAssemblyNames();

    private ImmutableArray<string> ReadFriendAssemblyNames()
    {
        var names = ImmutableArray.CreateBuilder<string>();
        foreach (var attribute in _assembly.GetCustomAttributesData())
        {
            try
            {
                if (attribute.AttributeType.FullName == FriendAssemblyAccess.AttributeName
                    && attribute.Constructor.GetParameters() is [var parameter]
                    && parameter.ParameterType.FullName == "System.String"
                    && attribute.ConstructorArguments.Count == 1
                    && attribute.ConstructorArguments[0].ArgumentType.FullName == "System.String"
                    && attribute.ConstructorArguments[0].Value is string name)
                    names.Add(name);
            }
            catch (Exception error) when (error is TypeLoadException or System.IO.FileNotFoundException
                or System.IO.FileLoadException or BadImageFormatException or CustomAttributeFormatException)
            {
                // Unreadable metadata never grants access. Do not instantiate attributes.
            }
        }
        return names.ToImmutable();
    }

    public NamespaceSymbol GlobalNamespace => _globalNamespace ??= (
        _modules.Length == 1
            ? _modules[0].GlobalNamespace
            : new MergedNamespaceSymbol(_modules.Select(x => x.GlobalNamespace), null));

    public IEnumerable<ModuleSymbol> Modules => _modules;

    internal PEModuleSymbol PrimaryModule =>
        _modules.Length > 0 ? _modules[0] : throw new InvalidOperationException("No modules assigned.");

    public NamedTypeSymbol? GetTypeByMetadataName(string fullyQualifiedPEName)
    {
        foreach (var module in _modules)
        {
            if (module.ResolveMetadataMember(GlobalNamespace, fullyQualifiedPEName) is NamedTypeSymbol type)
                return type;
        }

        return null;
    }

    public TypeSymbol? GetType(Type type)
    {
        foreach (var module in _modules)
        {
            if (module.GetType(type) is { } resolved)
                return resolved;
        }

        return null;
    }

    public NamedTypeSymbol? GetTypeBySimpleName(string name, int arity)
    {
        foreach (var type in MetadataState.GetTypesBySimpleName(name, arity))
        {
            if (GetType(type) is NamedTypeSymbol typeSymbol)
                return typeSymbol;
        }

        return null;
    }

    public ImmutableArray<NamedTypeSymbol> GetExtensionConversionContainers()
    {
        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        foreach (var type in MetadataState.GetExtensionConversionContainers())
        {
            if (GetType(type) is NamedTypeSymbol typeSymbol)
                builder.Add(typeSymbol);
        }

        return builder.ToImmutable();
    }

    public Assembly GetAssemblyInfo() => _assembly;

    internal PEMetadataAssemblyState MetadataState => _metadataState.Value;
}
