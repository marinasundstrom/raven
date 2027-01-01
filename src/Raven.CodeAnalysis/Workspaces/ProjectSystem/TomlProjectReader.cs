using System.Collections.Immutable;
using System.IO.Enumeration;

using Raven.CodeAnalysis.Macros;

using Tomlyn;
using Tomlyn.Model;

namespace Raven.CodeAnalysis;

internal static class TomlProjectReader
{
    internal static bool IsToml(string? path) =>
        string.Equals(Path.GetExtension(path), ".toml", StringComparison.OrdinalIgnoreCase);

    internal static bool CanOpen(string path)
    {
        try
        {
            return ReadTable(path).TryGetValue("project", out var value) && value is TomlTable;
        }
        catch (Exception ex) when (ex is IOException or InvalidDataException or UnauthorizedAccessException)
        {
            return false;
        }
    }

    private static TomlTable ReadTable(string path)
    {
        try
        {
            return TomlSerializer.Deserialize<TomlTable>(File.ReadAllText(path)) ?? new();
        }
        catch (TomlException ex)
        {
            throw new InvalidDataException($"Invalid TOML in '{path}': {ex.Message}", ex);
        }
    }

    internal static EvaluatedProject Read(string path, RavenProjectConventions conventions,
        string? framework, string? configuration)
    {
        var root = ReadTable(path);
        TomlTable Section(string key) => root.TryGetValue(key, out var value)
            ? value as TomlTable ?? throw Invalid(key) : new();
        InvalidDataException Invalid(string key) => new($"Invalid or missing '{key}' in '{path}'.");
        void ValidateKeys(TomlTable table, string prefix, params string[] keys)
        {
            foreach (var key in table.Keys)
                if (!keys.Contains(key, StringComparer.Ordinal))
                    throw new InvalidDataException($"Unknown key '{prefix}{key}' in '{path}'.");
        }

        ValidateKeys(root, "", "project", "dependencies", "build");
        var project = Section("project");
        ValidateKeys(project, "project.", "name", "version", "type", "target", "framework");
        string? Field(string key)
        {
            if (!project.TryGetValue(key, out var value))
                return null;
            return value is string text && !string.IsNullOrWhiteSpace(text) ? text : throw Invalid("project." + key);
        }

        var name = Field("name") ?? throw Invalid("project.name");
        if (name is "." or ".." || name.IndexOfAny(Path.GetInvalidFileNameChars()) >= 0 || name.Contains('\\') || name.Contains('/'))
            throw Invalid("project.name");
        var version = Field("version");
        var kind = Field("type") switch
        {
            null or "executable" => OutputKind.ConsoleApplication,
            "library" => OutputKind.DynamicallyLinkedLibrary,
            _ => throw Invalid("project.type")
        };
        var native = Field("target") switch
        {
            null or "dotnet" => false,
            "neoclr" => true,
            _ => throw Invalid("project.target")
        };
        if (Field("framework") is { } declaredFramework)
        {
            if (native)
                throw Invalid("project.framework");
            framework ??= declaredFramework;
        }

        var build = Section("build");
        ValidateKeys(build, "build.", "optimize", "sources", "project-references", "references");
        var optimize = build.TryGetValue("optimize", out var setting)
            ? setting as bool? ?? throw Invalid("build.optimize") : false;
        var packages = Section("dependencies").Select(item =>
            item.Value is string v && !string.IsNullOrWhiteSpace(v) && item.Key.Length > 0 &&
            item.Key.All(c => char.IsAsciiLetterOrDigit(c) || c is '.' or '_' or '-') && item.Key is not ("." or "..")
                ? new PackageReferenceInfo(item.Key, v) : throw Invalid("dependencies." + item.Key)).ToImmutableArray();

        var directory = Path.GetDirectoryName(path)!;
        ImmutableArray<string> Paths(string key)
        {
            if (!build.TryGetValue(key, out var value))
                return [];
            if (value is not TomlArray array)
                throw Invalid("build." + key);
            return array.Select(item => item is string text && !string.IsNullOrWhiteSpace(text)
                ? Path.GetFullPath(text, directory) : throw Invalid("build." + key)).ToImmutableArray();
        }

        var sources = build.ContainsKey("sources")
            ? Paths("sources").SelectMany(pattern => ExpandSource(pattern, path))
            : ImplicitSources(directory, conventions);
        var documents = sources.Distinct(StringComparer.Ordinal).Order(StringComparer.Ordinal)
            .Select(ProjectFileEvaluation.ReadDocument).ToImmutableArray();
        ImmutableArray<string> ReferencePaths(string key)
        {
            var paths = Paths(key).Distinct(StringComparer.Ordinal).ToImmutableArray();
            foreach (var reference in paths)
                if (!File.Exists(reference))
                    throw new FileNotFoundException($"Missing '{key}' input '{reference}' from '{path}'.", reference);
            return paths;
        }

        var config = conventions.NormalizeConfiguration(configuration);
        var outputDirectory = Path.Combine(directory, "bin", native ? "neoclr" : config);
        var properties = ImmutableDictionary<string, string>.Empty;
        if (native)
            properties = properties.Add("RavenMetadataFormat", "NeoCLR").Add("RavenUseProjectSdk", "true");
        var options = (native ? CompilationOptions.NeoCLR : new CompilationOptions())
            .WithOutputKind(kind).WithOptimizationLevel(optimize ? OptimizationLevel.Release : OptimizationLevel.Debug);
        return new(Name: name, AssemblyName: name, TargetFramework: framework, Configuration: config,
            OutputDirectory: outputDirectory, OutputPath: Path.Combine(outputDirectory, name + ".dll"),
            CompilationOptions: options, Documents: documents, EmbeddedResources: [], MetadataReferencePaths: ReferencePaths("references"),
            ProjectReferencePaths: ReferencePaths("project-references"), AnalyzerReferencePaths: [], GeneratorReferencePaths: [], PackageReferences: packages,
            FrameworkReferences: [], PreludeOptions: new(false, []),
            GeneratedSourceDirectory: conventions.GetGeneratedSourceDirectory(directory, config),
            DocumentationOptions: new(), IsCompilerPlugin: !native && documents.Any(document =>
                LocalMacroSyntaxClassifier.IsCompilerPluginTree(SyntaxTree.ParseText(document.Text, path: document.FilePath!))), ParseOptions: new() { EnableCharKeyword = !native },
            HasNetCoreReference: false, UseHostFrameworkReferences: !native, EnableWindowsTargeting: false,
            EvaluationInputPaths: [path], CompilerGeneratedFilesOutputPath: null, TargetProperties: properties)
        { PackageVersion = version };
    }

    private static IEnumerable<string> ImplicitSources(string directory, RavenProjectConventions conventions)
    {
        var files = new FileSystemEnumerable<string>(directory, (ref FileSystemEntry entry) => entry.ToFullPath(),
            new EnumerationOptions { RecurseSubdirectories = true, AttributesToSkip = FileAttributes.ReparsePoint, IgnoreInaccessible = false })
        {
            ShouldRecursePredicate = (ref FileSystemEntry entry) => !RavenProjectConventions.IsExcludedDirectory(entry.FileName),
            ShouldIncludePredicate = (ref FileSystemEntry entry) => !entry.IsDirectory
        };
        return files.Where(file => conventions.IsImplicitSourceFile(directory, file));
    }

    private static IEnumerable<string> ExpandSource(string pattern, string manifest)
    {
        var directory = Path.GetDirectoryName(pattern)!;
        var name = Path.GetFileName(pattern);
        if (!RavenFileExtensions.HasRavenExtension(name) || directory.IndexOfAny(['*', '?']) >= 0)
            throw new InvalidDataException($"Invalid source pattern '{pattern}' in '{manifest}'.");
        if (name.IndexOfAny(['*', '?']) < 0)
        {
            if (!File.Exists(pattern))
                throw new FileNotFoundException($"Source '{pattern}' from '{manifest}' was not found.", pattern);
            return [pattern];
        }

        return Directory.GetFiles(directory, name);
    }
}
