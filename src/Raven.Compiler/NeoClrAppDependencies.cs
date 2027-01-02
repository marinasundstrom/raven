#if NEOCLR_METADATA
using System.Globalization;
using System.Text.Json;
using Raven.CodeAnalysis.NeoClr;

namespace Raven;

internal static class NeoClrAppDependencies
{
    // The target's catalogue owns framework names. A similarly named private
    // file must never shadow the installed framework.
    public static IReadOnlyList<string> Resolve(string output, NeoClrProjectConfiguration config, bool stage)
    {
        var directory = Path.GetDirectoryName(output)!;
        var framework = config.SharedFrameworkPaths.ToHashSet(OperatingSystem.IsWindows() ? StringComparer.OrdinalIgnoreCase : StringComparer.Ordinal);
        var privateFiles = new SortedDictionary<string, NeoClrMetadataReference>(StringComparer.OrdinalIgnoreCase);
        foreach (var reference in config.Catalog.References.OfType<NeoClrMetadataReference>())
        {
            var id = reference.Definition.Identity;
            var source = reference.FilePath!;
            if (framework.Contains(source))
                continue;

            ValidateName(id.Name);
            if (string.Equals(id.Name, Path.GetFileNameWithoutExtension(output), StringComparison.OrdinalIgnoreCase) ||
                !privateFiles.TryAdd(id.Name, reference))
                throw new InvalidDataException("Conflicting private assembly name: " + id.Name);
        }

        foreach (var (name, entry) in privateFiles)
        {
            var destination = Path.Combine(directory, name + ".dll");
            if (framework.Comparer.Equals(entry.FilePath!, destination))
                continue;
            if (config.ReferencePaths.Contains(destination, framework.Comparer))
                throw new InvalidDataException("Staging would overwrite a compiler input: " + destination);
            // Stage the exact image used for binding, even if its source was rebuilt.
            if (stage) Replace(destination, temp => File.WriteAllBytes(temp, entry.Definition.Write()));
        }

        var dependencies = privateFiles.Select(pair =>
        {
            var id = pair.Value.Definition.Identity;
            return new
            {
                identity = new[] { id.Name, id.Version.ToString(), id.Culture, id.PublicKeyToken, id.Flags.ToString(CultureInfo.InvariantCulture) },
                path = pair.Key + ".dll"
            };
        });
        if (stage) Replace(Path.ChangeExtension(output, ".deps.json"), temp =>
            File.WriteAllBytes(temp, JsonSerializer.SerializeToUtf8Bytes(new { version = 1, dependencies })));
        return config.ReferencePaths.Where(p => framework.Contains(p))
            .Concat(privateFiles.Keys.Select(name => Path.Combine(directory, name + ".dll"))).ToArray();
    }

    private static void ValidateName(string name)
    {
        if (name is "" or "." or ".." || name.IndexOfAny("/\\:<>|\"?*".ToCharArray()) >= 0 || name.Any(char.IsControl))
            throw new InvalidDataException("Assembly name is not a portable filename: " + name);
    }

    private static void Replace(string path, Action<string> write)
    {
        var temp = path + "." + Guid.NewGuid().ToString("N") + ".tmp";
        try
        {
            write(temp);
            File.Move(temp, path, true);
        }
        finally
        {
            File.Delete(temp);
        }
    }
}
#endif
