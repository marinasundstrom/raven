using System.Reflection;

using Mono.Cecil;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.CodeGen;

// Cecil needs enum definitions when writing optional-parameter constants. Resolve
// those definitions from explicit compilation references, including image-backed
// references whose temporary file name differs from their assembly identity.
internal sealed class CompilationReferenceAssemblyResolver : DefaultAssemblyResolver
{
    private readonly Dictionary<string, string> _paths = new(StringComparer.OrdinalIgnoreCase);
    private readonly Dictionary<string, AssemblyDefinition> _resolved = new(StringComparer.OrdinalIgnoreCase);

    private readonly Dictionary<string, AssemblyNameReference> _targets = new(StringComparer.OrdinalIgnoreCase);

    internal IReadOnlyDictionary<string, AssemblyNameReference> TargetReferences => _targets;

    public CompilationReferenceAssemblyResolver(IEnumerable<PortableExecutableReference> references)
    {
        var directories = new HashSet<string>(StringComparer.Ordinal);
        foreach (var reference in references)
        {
            var path = reference.FilePath;
            // Framework inputs can include native DLLs that semantic import also skips.
            try
            {
                var identity = DotNetMetadataContextFactory.ReadAssemblyName(path);
                _paths.TryAdd(identity.FullName, path);
                AddTarget(identity);
            }
            catch (BadImageFormatException)
            {
                continue;
            }

            if (Path.GetDirectoryName(path) is { Length: > 0 } directory)
                directories.Add(directory);
        }

        // Forwarded framework types may use implementation assemblies absent
        // from the reference pack. Only supplement missing simple names.
        foreach (var directory in directories)
        {
            if (SharedFrameworkDirectory(directory) is not { } shared)
                continue;

            foreach (var path in Directory.EnumerateFiles(shared, "*.dll"))
            {
                try
                {
                    AddTarget(DotNetMetadataContextFactory.ReadAssemblyName(path));
                }
                catch (BadImageFormatException) { }
                catch (FileLoadException) { }
                catch (FileNotFoundException) { }
            }
        }
    }

    private static string? SharedFrameworkDirectory(string directory)
    {
        // packs/<framework>.Ref/<version>/ref/<tfm> maps to shared/<framework>/<version>.
        var reference = new DirectoryInfo(directory).Parent;
        if (reference?.Name.Equals("ref", StringComparison.OrdinalIgnoreCase) != true ||
            reference.Parent is not { } version || version.Parent is not { } pack ||
            !pack.Name.EndsWith(".Ref", StringComparison.OrdinalIgnoreCase) ||
            pack.Parent is not { } packs || !packs.Name.Equals("packs", StringComparison.OrdinalIgnoreCase) ||
            packs.Parent is not { } root)
            return null;

        var shared = Path.Combine(root.FullName, "shared", pack.Name[..^4], version.Name);
        return Directory.Exists(shared) ? shared : null;
    }

    private void AddTarget(AssemblyName identity)
    {
        if (!string.IsNullOrWhiteSpace(identity.Name) && !_targets.ContainsKey(identity.Name))
            _targets.Add(identity.Name, CreateReference(identity));
    }

    internal static AssemblyNameReference CreateReference(AssemblyName identity)
    {
        var name = identity.Name ?? throw new ArgumentNullException(nameof(identity.Name));
        var reference = new AssemblyNameReference(name, identity.Version ?? new Version(0, 0, 0, 0))
        {
            Culture = identity.CultureName ?? string.Empty
        };
        if (identity.GetPublicKeyToken() is { Length: > 0 } token)
            reference.PublicKeyToken = token;
        return reference;
    }

    public override AssemblyDefinition Resolve(AssemblyNameReference name, ReaderParameters parameters)
    {
        var fullName = name.FullName;
        if (_resolved.TryGetValue(fullName, out var resolved))
            return resolved;
        if (!_paths.TryGetValue(fullName, out var path))
            return base.Resolve(name, parameters);

        var assembly = AssemblyDefinition.ReadAssembly(path, new ReaderParameters
        {
            AssemblyResolver = this,
            InMemory = true,
            ReadingMode = ReadingMode.Deferred
        });
        RegisterAssembly(assembly);
        _resolved.Add(fullName, assembly);
        return assembly;
    }
}
