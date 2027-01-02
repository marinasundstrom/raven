#if NEOCLR_METADATA
using System.Security.Cryptography;
using System.Text;
using System.Text.Json;
using Raven.CodeAnalysis;
using Raven.CodeAnalysis.NeoClr;

namespace Raven;

// A receipt contains a digest, never paths or arguments trusted by the launcher.
internal sealed record NeoClrBuildReceipt(string PathName, string Inputs, string[] Outputs)
{
    internal static NeoClrBuildReceipt? Create(Project project, RavenProjectSystemService service, IReadOnlyList<string> metadata,
        NeoClrProjectConfiguration config, string output, IReadOnlyList<string> runtimeReferences, bool stage,
        string? xml, string? markdown, Compilation? generatedCompilation)
    {
        if (config.Catalog.NativeCore is null || config.OutputFormat != NeoClrOutputFormat.Native ||
            generatedCompilation?.GeneratorDiagnostics.IsEmpty == false || project.MacroReferences.Count != 0 ||
            project.AnalyzerReferences.Count != 0 || project.CompilerGeneratedFilesOutputPath is not null)
            return null;

        var path = project.FilePath!;
        var evaluation = service.GetEvaluatedProject(path);
        var references = config.Catalog.Dependencies.ToDictionary(
            d => ((NeoClrMetadataReference)d.Reference).FilePath!, d => d.NativeArtifactSha256, StringComparer.Ordinal);
        var paths = evaluation.EvaluationInputPaths.Concat(evaluation.SdkInputPaths)
            .Concat(project.EmbeddedResources.Select(r => r.FilePath))
            .Concat(metadata).Except(references.Keys, StringComparer.Ordinal)
            .Concat(Directory.EnumerateFiles(AppContext.BaseDirectory, "*.dll"))
            .Distinct(StringComparer.Ordinal).Order(StringComparer.Ordinal);
        // Keep document order and hash the text actually loaded into the workspace.
        var options = evaluation.CompilationOptions;
        var parse = evaluation.ParseOptions;
        var inputs = new
        {
            project.AssemblyName, project.TargetFramework, output, config.ObjectRootPath, config.RuntimeSeedPath,
            Settings = EffectiveOptions(options, parse),
            Properties = evaluation.TargetProperties.OrderBy(p => p.Key, StringComparer.Ordinal),
            Documents = project.Documents.Select(d => new { d.Name, d.FilePath, Text = Convert.ToHexString(d.Text.GetChecksum().AsSpan()) }),
            // The workspace has already run external generators. Include their actual
            // output, even when it depends on inputs outside the project graph.
            Generators = evaluation.GeneratorReferencePaths.Select(p => new { Path = p, Hash = FileHash(p) }),
            CompilationTrees = generatedCompilation?.SyntaxTrees
                .Select(tree => new { tree.FilePath, Text = Convert.ToHexString(tree.GetText().GetChecksum().AsSpan()) }),
            Resources = project.EmbeddedResources,
            Documentation = project.DocumentationOptions,
            References = config.ReferencePaths.Select(path => new { path, Hash = references[path] }),
            Shared = config.SharedFrameworkPaths.Order(StringComparer.Ordinal),
            Files = paths.Select(p => new { Path = p, Hash = ContentHash(p) })
        };
        var outputs = new List<string> { output };
        if (xml is not null) outputs.Add(xml);
        if (markdown is not null) outputs.Add(markdown);
        if (stage)
        {
            outputs.Add(Path.ChangeExtension(output, ".deps.json"));
            outputs.AddRange(runtimeReferences.Except(config.SharedFrameworkPaths, StringComparer.Ordinal));
        }
        var digest = Digest(JsonSerializer.Serialize(inputs));
        var receipt = ReceiptPath(path, output);
        return new(receipt, digest, outputs.ToArray());
    }

    // Both checks must distinguish the same evaluated compiler and parser settings.
    internal static object EffectiveOptions(CompilationOptions options, ParseOptions parse) => new
    {
        options.OutputKind, options.OptimizationLevel, options.AllowUnsafe, options.AllowNullableValueTypes, options.AllowGlobalStatements,
        options.AllowNamespaceMembers, options.AllowNamespaceMemberImports, options.RunAnalyzers,
        options.EnableIsNotNullNarrowing, options.FrameworkProjectionMode, options.ReturnedValueHandlingMode,
        options.SynthesizeStructuralToString, options.EmbedCoreTypes,
        Disabled = options.DisabledAnalyzers.Order(StringComparer.Ordinal),
        Enabled = options.EnabledAnalyzers.Order(StringComparer.Ordinal),
        Diagnostics = options.SpecificDiagnosticOptions.OrderBy(p => p.Key, StringComparer.Ordinal),
        Constants = options.ExternalConstantValues.OrderBy(p => p.Key, StringComparer.Ordinal),
        parse.EnableCharKeyword, parse.Kind, parse.DocumentationMode, parse.DocumentationFormat,
        Features = parse.Features.OrderBy(p => p.Key, StringComparer.Ordinal),
        Symbols = parse.PreprocessorSymbolNames.Order(StringComparer.Ordinal),
    };

    internal static string ReceiptPath(string project, string output)
    {
        var standard = Path.Combine(Path.GetDirectoryName(project)!, "bin", "neoclr");
        var suffix = Path.GetDirectoryName(output) == standard ? "" : "." + Digest(output);
        return Path.Combine(Path.GetDirectoryName(project)!, "obj", "neo", "build",
            Path.GetFileName(project) + suffix + ".sha256");
    }

    private static string Digest(string text) => Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(text)));

    internal static string? FileHash(string path)
    {
        if (!File.Exists(path)) return null;
        using var stream = File.OpenRead(path);
        return Convert.ToHexString(SHA256.HashData(stream));
    }

    internal static string MutexName(string output) =>
        "raven-build-" + Digest(OperatingSystem.IsWindows() ? output.ToUpperInvariant() : output);

    internal static string? ContentHash(string path)
    {
        if (!Directory.Exists(path)) return FileHash(path);
        var files = Directory.EnumerateFiles(path, "*", SearchOption.AllDirectories)
            .Order(StringComparer.Ordinal).Select(p => new { Path = p, Hash = FileHash(p) });
        return Digest(JsonSerializer.Serialize(files));
    }

    private string? Current()
    {
        var hashes = Outputs.Select(ContentHash).ToArray();
        return hashes.Contains(null) ? null : Digest(JsonSerializer.Serialize(new { Inputs, Outputs, hashes }));
    }

    internal bool IsCurrent() => File.Exists(PathName) && File.ReadAllText(PathName) == Current();

    internal void Save()
    {
        var digest = Current();
        if (digest is null) return;
        Directory.CreateDirectory(Path.GetDirectoryName(PathName)!);
        var temp = PathName + "." + Guid.NewGuid().ToString("N") + ".tmp";
        try
        {
            File.WriteAllText(temp, digest);
            File.Move(temp, PathName, true);
        }
        finally { File.Delete(temp); }
    }
}
#endif
