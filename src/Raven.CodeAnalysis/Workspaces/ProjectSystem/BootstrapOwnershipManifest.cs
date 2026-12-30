using System.Text.Json;
using System.Text.Json.Serialization;

using Raven.CodeAnalysis;

namespace Raven.CodeAnalysis;

// Host configuration only: it selects semantic contracts and checks ownership, not metadata representation.
internal sealed record BootstrapSourceLibrary(string AssemblyName, string[] Sources, string[] Types);
internal sealed record BootstrapOwnershipManifest(int Version, BootstrapSourceLibrary[] Libraries, RuntimeIterationContract? Iteration = null, RuntimeTypeOfContract? TypeOf = null, RuntimePropagationContract? Propagation = null, RuntimeUnitContract? Unit = null, RuntimeSelfTypeContract? Self = null, Dictionary<string, string>? NativePrimitives = null, RuntimeDisposalContract? Disposal = null, RuntimeFailureContract? Failure = null)
{
    private static readonly JsonSerializerOptions SerializerOptions = new()
    {
        PropertyNameCaseInsensitive = true,
        UnmappedMemberHandling = JsonUnmappedMemberHandling.Disallow
    };

    internal static BootstrapOwnershipManifest Read(string path)
    {
        if (new FileInfo(path).Length > 1024 * 1024) throw new InvalidDataException("Bootstrap ownership manifest exceeds 1 MiB.");
        BootstrapOwnershipManifest manifest;
        try
        {
            manifest = JsonSerializer.Deserialize<BootstrapOwnershipManifest>(File.ReadAllText(path), SerializerOptions) ?? throw new InvalidDataException("Empty bootstrap ownership manifest.");
        }
        catch (JsonException error) { throw new InvalidDataException("Malformed bootstrap ownership manifest: " + error.Message, error); }
        if (manifest.Version != 1 || manifest.Libraries is not { Length: > 0 and <= 32 })
            throw new InvalidDataException("Unsupported bootstrap ownership manifest version or library catalog.");
        var types = new Dictionary<string, string>(StringComparer.Ordinal);
        var names = new HashSet<string>(StringComparer.Ordinal);
        foreach (var library in manifest.Libraries)
        {
            if (library is null || string.IsNullOrWhiteSpace(library.AssemblyName) || !names.Add(library.AssemblyName) ||
                library.Sources is not { Length: > 0 and <= 256 } || library.Sources.Any(string.IsNullOrWhiteSpace) ||
                library.Types is not { Length: > 0 and <= 4096 })
                throw new InvalidDataException("Invalid bootstrap source-library declaration.");
            foreach (var type in library.Types)
                if (string.IsNullOrWhiteSpace(type) || !types.TryAdd(type, library.AssemblyName))
                    throw new InvalidDataException("Duplicate or invalid bootstrap type owner: " + type);
        }
        bool OwnedBy(string? typeName, string assemblyName)
            => typeName is not null && types.TryGetValue(typeName, out var owner) && owner == assemblyName;

        if (manifest.Iteration is { } iteration &&
            (!OwnedBy(iteration.IterableTypeName, iteration.AssemblyName) ||
             !OwnedBy(iteration.IteratorTypeName, iteration.AssemblyName)))
            throw new InvalidDataException("Iteration contracts must belong to their declared source library.");
        if (manifest.Disposal is { } disposal && !OwnedBy(disposal.InterfaceTypeName, disposal.AssemblyName))
            throw new InvalidDataException("Disposal contract must belong to its declared source library.");
        if (manifest.Failure is { } failure && (!names.Contains(failure.AssemblyName) ||
            string.IsNullOrWhiteSpace(failure.NamespaceName) || string.IsNullOrWhiteSpace(failure.FunctionName)))
            throw new InvalidDataException("Failure contract must name its declared source-library owner and namespace function.");
        foreach (var (name, owner) in manifest.NativePrimitives ?? [])
            if (!OwnedBy(name, owner) || (name != "System.Runtime.Value" && !NativePrimitiveSpecialType(name, out _)))
                throw new InvalidDataException("Native primitive must name its declared source-library owner: " + name);
        return manifest;
    }

    internal CompilationOptions Apply(CompilationOptions options, string? outputAssemblyName = null, string? primitiveCoreAssemblyName = null)
    {
        var configured = options.WithRuntimeIterationContract(Iteration)
            .WithRuntimeTypeOfContract(TypeOf).WithRuntimePropagationContract(Propagation)
            .WithRuntimeSelfTypeContract(Self).WithRuntimeFailureContract(Failure);
        if (Disposal is not null)
            configured = configured.WithRuntimeDisposalContract(Disposal);
        if (NativePrimitives is { Count: > 0 })
        {
            if (options.TargetPlatform != TargetPlatform.NeoCLR || primitiveCoreAssemblyName is null || outputAssemblyName is null)
                throw new InvalidDataException("Native primitive providers require an explicit NeoCLR core and output identity.");
            // Source implementations retain bootstrap scalar spellings and select source member declarations.
            // Consumers select the completed native declaration, with no fallback on failure.
            var providers = new Dictionary<SpecialType, string>();
            var sourcePrimitives = new List<SpecialType>();
            foreach (var (name, owner) in NativePrimitives)
            {
                if (name == "System.Runtime.Value")
                    continue;
                NativePrimitiveSpecialType(name, out var special);
                if (owner == outputAssemblyName)
                    sourcePrimitives.Add(special);
                else
                    providers.Add(special, owner);
            }
            configured = configured.WithMetadataImportOptions(new MetadataImportOptions(primitiveCoreAssemblyName, providers, sourcePrimitives));
        }
        return Unit is null ? configured : configured.WithRuntimeUnitContract(Unit);
    }

    internal static bool NativePrimitiveSpecialType(string name, out SpecialType special)
    {
        if (name == "System.Character") { special = SpecialType.System_Char; return true; }
        special = SpecialType.None;
        return name.StartsWith("System.", StringComparison.Ordinal) && Enum.TryParse(name.Replace('.', '_'), out special) &&
            special is SpecialType.System_SByte or SpecialType.System_Byte or SpecialType.System_Int16 or SpecialType.System_UInt16 or
                SpecialType.System_Int32 or SpecialType.System_UInt32 or SpecialType.System_Int64 or SpecialType.System_UInt64 or SpecialType.System_IntPtr or SpecialType.System_UIntPtr or
                SpecialType.System_Single or SpecialType.System_Double or SpecialType.System_String or SpecialType.System_Boolean or SpecialType.System_RuntimeTypeHandle;
    }

    internal void Validate(Compilation compilation)
    {
        // Force normal symbol setup before enumerating the selected input catalog.
        _ = compilation.GetSpecialType(SpecialType.System_Object);
        var assemblies = compilation.ReferencedAssemblySymbols.Prepend(compilation.Assembly).ToArray();
        if (Self is not null && compilation.ResolveRuntimeSelfType() is null)
            throw new InvalidDataException("Bootstrap Self contract requires its exact configured marker identity.");
        foreach (var (name, owner) in NativePrimitives ?? [])
        {
            if (name == "System.Runtime.Value") continue; // Nominal ownership is checked below; Value is not a CLI special type.
            NativePrimitiveSpecialType(name, out var special);
            if (owner != compilation.Assembly.Name && compilation.GetSpecialType(special) is var selected &&
                (selected.TypeKind == TypeKind.Error || selected.SpecialType != special || selected.ContainingAssembly?.Name != owner))
                throw new InvalidDataException("Missing or incompatible native primitive provider: " + name + " in " + owner);
        }
        foreach (var library in Libraries)
            foreach (var name in library.Types)
            {
                _ = compilation.GetTypeByMetadataName(name);
                var native = NativePrimitives?.ContainsKey(name) == true;
                var replacesBootstrap = native ||
                    Unit is { } unit && unit.TypeName == name && unit.AssemblyName == library.AssemblyName;
                var matches = new HashSet<NamedTypeSymbol>(native
                    ? ReferenceEqualityComparer.Instance : SymbolEqualityComparer.Default);
                foreach (var assembly in assemblies)
                {
                    var type = assembly.GetTypeByMetadataName(name);
                    // Native extension containers lift receiver parameters onto methods;
                    // the ownership manifest names their emitted nongeneric container.
                    if (type is null && ReferenceEquals(assembly, compilation.Assembly))
                    {
                        var separator = name.LastIndexOf('.');
                        NamespaceSymbol? ns = assembly.GlobalNamespace;
                        if (separator >= 0)
                            foreach (var part in name[..separator].Split('.'))
                                ns = ns?.GetMembers(part).OfType<NamespaceSymbol>().FirstOrDefault();
                        type = ns?.GetMembers(name[(separator + 1)..]).OfType<Raven.CodeAnalysis.Symbols.SourceNamedTypeSymbol>()
                            .Where(candidate => candidate.IsExtensionDeclaration).Distinct(SymbolEqualityComparer.Default).Cast<NamedTypeSymbol>().SingleOrDefault();
                    }
                    if (type is null) continue;
                    if (replacesBootstrap && compilation.Options.MetadataImportOptions?.UseNativeMetadata != true &&
                        type.ContainingAssembly?.Name == compilation.Options.MetadataImportOptions?.CoreAssemblyName) continue;
                    matches.Add(type);
                }
                if (matches.Count != 1 || matches.Single().ContainingAssembly?.Name != library.AssemblyName)
                    throw new InvalidDataException($"Bootstrap ownership for '{name}' requires exactly one declaration in '{library.AssemblyName}'; found " +
                        (matches.Count == 0 ? "none." : string.Join(", ", matches.Select(t => t.ContainingAssembly?.Name).Order()) + "."));
            }
    }
}
