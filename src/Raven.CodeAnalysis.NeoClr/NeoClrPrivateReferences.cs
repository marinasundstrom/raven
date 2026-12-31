using System.Text.Json;

using NeoCLR.Metadata.Experimental;

namespace Raven.CodeAnalysis.NeoClr;

// Only SDK project loading opts into private sibling discovery. The general
// metadata reader continues to use its explicitly supplied resolver.
internal static class NeoClrPrivateReferences
{
    internal static Dictionary<string, string> Framework(string core)
    {
        var lib = Path.GetDirectoryName(core)!;
        var path = Path.Combine(lib, "bundle.json");
        var paths = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        if (File.Exists(path))
        {
            using var json = JsonDocument.Parse(File.ReadAllBytes(path));
            foreach (var item in json.RootElement.GetProperty("assemblyNames").EnumerateArray())
            {
                var name = item.GetString()!;
                paths.Add(name, Path.Combine(lib, name + ".dll"));
            }
        }
        paths.TryAdd(Path.GetFileNameWithoutExtension(core), core);
        return paths;
    }

    internal static IReadOnlyList<string> Expand(IReadOnlyList<string> paths, Dictionary<string, string> framework)
    {
        var result = paths.ToList();
        var sharedPaths = framework.Values.ToHashSet(OperatingSystem.IsWindows() ? StringComparer.OrdinalIgnoreCase : StringComparer.Ordinal);
        var known = new HashSet<string>(framework.Keys, StringComparer.OrdinalIgnoreCase);
        var pending = new Queue<(string Source, string Name)>();
        void Inspect(string path)
        {
            if (sharedPaths.Contains(path))
                return;
            using var stream = File.OpenRead(path);
            if (stream.Length > RuntimeAssemblyContainer.MaxLibraryImageSize)
                throw new InvalidDataException("Metadata image exceeds limit: " + path);
            var image = new byte[checked((int)stream.Length)];
            stream.ReadExactly(image);
            if (!image.AsSpan().StartsWith("NEOX"u8))
            {
                known.Add(Path.GetFileNameWithoutExtension(path));
                return;
            }
            using var module = JsonDocument.Parse(NativeModuleContainer.Read(image));
            var assembly = module.RootElement.GetProperty("assemblies")[0];
            var declared = assembly.GetProperty("name").GetString()!;
            if (framework.ContainsKey(declared))
                throw new InvalidDataException("Private reference conflicts with framework assembly: " + path);
            known.Add(declared);
            foreach (var reference in assembly.GetProperty("references").EnumerateArray())
            {
                var identity = JsonSerializer.Deserialize<string[]>(reference.GetString()!);
                if (identity is not { Length: 5 })
                    throw new InvalidDataException("Invalid assembly reference in " + path);
                pending.Enqueue((path, identity[0]));
            }
        }
        foreach (var path in paths)
            Inspect(path);
        while (pending.TryDequeue(out var item))
        {
            if (known.Contains(item.Name))
                continue;
            if (item.Name is "" or "." or ".." || item.Name.IndexOfAny("/\\:<>|\"?*".ToCharArray()) >= 0 || item.Name.Any(char.IsControl))
                throw new InvalidDataException("Invalid dependency name in " + item.Source);
            var adjacent = Path.Combine(Path.GetDirectoryName(item.Source)!, item.Name + ".dll");
            if (!File.Exists(adjacent))
                throw new InvalidDataException($"{item.Source} requires {item.Name}; supply its matching DLL.");
            Inspect(adjacent);
            if (!known.Contains(item.Name))
                throw new InvalidDataException("Dependency identity mismatch: " + adjacent);
            result.Add(adjacent);
        }
        return result;
    }
}
