using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;

namespace Raven.CodeAnalysis;

internal sealed class MsBuildMetadataProjectGraph(
    MsBuildProjectEvaluationCache cache,
    IProjectMetadataProvider? provider,
    string? targetFramework,
    string? configuration)
{
    internal IReadOnlyList<string> GetBuildOrder(string projectFilePath)
    {
        var root = EvaluateRoot(projectFilePath);
        return Traverse(projectFilePath, root).Select(static node => node.Path).ToArray();
    }

    internal string[] GetReferences(string projectFilePath, MsBuildProjectEvaluationResult root)
        => CollectReferences(Traverse(projectFilePath, root), validateArtifacts: true);

    internal IReadOnlyList<string> GetInputPaths(string projectFilePath)
    {
        var root = EvaluateRoot(projectFilePath);
        var inputs = new List<string>();
        string[] references;
        if (provider is not null && MatchesFormat(root, provider))
        {
            var nodes = Traverse(projectFilePath, root);
            references = CollectReferences(nodes, validateArtifacts: false);
            inputs.AddRange(references);
            foreach (var node in nodes)
            {
                inputs.AddRange(provider.GetInputPaths(node.Path, node.Evaluation.TargetProperties));
                inputs.Add(node.Path);
                foreach (var plugin in node.Plugins)
                {
                    inputs.AddRange(plugin.EvaluationInputPaths);
                    inputs.AddRange(GetCompilerPluginRebuildInputs(plugin));
                }

                foreach (var input in node.Evaluation.EvaluationInputPaths)
                {
                    if (input.EndsWith(".props", StringComparison.OrdinalIgnoreCase) ||
                        input.EndsWith(".targets", StringComparison.OrdinalIgnoreCase))
                        inputs.Add(input);
                }
            }
        }
        else
        {
            references = root.MetadataReferencePaths.ToArray();
            inputs.AddRange(references);
        }

        foreach (var path in references)
        {
            inputs.Add(Path.ChangeExtension(path, ".xml"));
            inputs.Add(Path.ChangeExtension(path, ".docs"));
        }

        if (provider is not null && !MatchesFormat(root, provider))
            inputs.AddRange(provider.GetInputPaths(projectFilePath, root.TargetProperties));
        return inputs.Distinct(StringComparer.OrdinalIgnoreCase).ToArray();
    }

    private MsBuildProjectEvaluationResult EvaluateRoot(string path)
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        if (!File.Exists(path))
            throw new FileNotFoundException("Project file not found.", path);

        return cache.Evaluate(path, targetFramework, configuration);
    }

    private static bool MatchesFormat(MsBuildProjectEvaluationResult evaluation, IProjectMetadataProvider provider)
        => string.Equals(evaluation.TargetProperties.GetValueOrDefault("RavenMetadataFormat"),
            provider.MetadataFormat, StringComparison.OrdinalIgnoreCase);

    private List<Node> Traverse(string projectFilePath, MsBuildProjectEvaluationResult root)
    {
        var traversal = new Traversal(cache, provider, targetFramework, configuration, root.CompilationOptions.TargetPlatform);
        traversal.Visit(Path.GetFullPath(projectFilePath), root, isRoot: true);
        return traversal.Ordered;
    }

    private string[] CollectReferences(List<Node> nodes, bool validateArtifacts)
    {
        var paths = new List<string>();
        foreach (var node in nodes)
        {
            var evaluation = node.Evaluation;
            var references = evaluation.MetadataReferencePaths;
            if (references.Length > 1 && references.Distinct(StringComparer.OrdinalIgnoreCase).Count() != references.Length)
                throw new InvalidDataException("Duplicate explicit metadata reference in project: " + node.Path);

            paths.AddRange(references);
            if (node == nodes[^1])
                continue;

            var output = provider!.GetOutputPath(node.Path, evaluation.AssemblyName);
            if (validateArtifacts)
                provider.ValidateProjectArtifact(output, evaluation.AssemblyName);
            paths.Add(output);
        }

        return paths.Distinct(StringComparer.OrdinalIgnoreCase).ToArray();
    }

    private sealed class Node(string path, MsBuildProjectEvaluationResult evaluation)
    {
        internal string Path { get; } = path;
        internal MsBuildProjectEvaluationResult Evaluation { get; } = evaluation;
        internal List<MsBuildProjectEvaluationResult> Plugins { get; } = [];
    }

    // One traversal owns its snapshots. A later request rechecks the service cache.
    private sealed class Traversal(
        MsBuildProjectEvaluationCache cache,
        IProjectMetadataProvider? provider,
        string? targetFramework,
        string? configuration,
        TargetPlatform platform)
    {
        private readonly HashSet<string> _active = new(StringComparer.OrdinalIgnoreCase);
        private readonly HashSet<string> _visited = new(StringComparer.OrdinalIgnoreCase);
        private readonly Dictionary<(string Path, string? Framework, string? Configuration), MsBuildProjectEvaluationResult> _evaluations = [];
        internal List<Node> Ordered { get; } = [];

        private MsBuildProjectEvaluationResult Evaluate(string path, string? framework, string? config)
        {
            var key = (path, framework, config);
            if (!_evaluations.TryGetValue(key, out var result))
            {
                result = cache.Evaluate(path, framework, config);
                _evaluations.Add(key, result);
            }

            return result;
        }

        internal void Visit(string path, MsBuildProjectEvaluationResult evaluation, bool isRoot)
        {
            if (provider is null || !MatchesFormat(evaluation, provider) || evaluation.CompilationOptions.TargetPlatform != platform)
                throw new NotSupportedException("Project reference requires the same explicit metadata target: " + path);
            if (!evaluation.PackageReferences.IsEmpty || !evaluation.FrameworkReferences.IsEmpty)
                throw new NotSupportedException("Explicit metadata projects do not support PackageReference or FrameworkReference: " + path);
            if (!isRoot && evaluation.CompilationOptions.OutputKind != OutputKind.DynamicallyLinkedLibrary)
                throw new NotSupportedException("Project reference must produce a library: " + path);

            var node = new Node(path, evaluation);
            _active.Add(path);
            foreach (var dependency in evaluation.ProjectReferencePaths)
            {
                if (!File.Exists(dependency))
                    throw new FileNotFoundException("Referenced project file not found.", dependency);

                // Plugin classification uses the consuming project's effective settings.
                var candidate = Evaluate(dependency, evaluation.TargetFramework, evaluation.Configuration);
                if (candidate.IsCompilerPlugin)
                {
                    node.Plugins.Add(candidate);
                    continue;
                }

                if (_active.Contains(dependency))
                    throw new InvalidOperationException("Cyclic project reference: " + dependency);
                if (!_visited.Contains(dependency))
                    Visit(dependency, Evaluate(dependency, targetFramework, configuration), isRoot: false);
            }

            _active.Remove(path);
            _visited.Add(path);
            Ordered.Add(node);
        }
    }

    internal static IEnumerable<string> GetCompilerPluginRebuildInputs(MsBuildProjectEvaluationResult evaluation)
    {
        foreach (var document in evaluation.Documents)
        {
            if (!string.IsNullOrWhiteSpace(document.FilePath))
                yield return document.FilePath!;
        }

        foreach (var metadataReferencePath in evaluation.MetadataReferencePaths)
            yield return metadataReferencePath;

        foreach (var projectReferencePath in evaluation.ProjectReferencePaths)
        {
            yield return projectReferencePath;

            var referencedOutput = MsBuildProjectEvaluator.TryResolveReferencedProjectOutputPath(
                projectReferencePath,
                evaluation.Configuration,
                evaluation.TargetFramework);

            if (!string.IsNullOrWhiteSpace(referencedOutput))
                yield return referencedOutput!;
        }

    }
}
