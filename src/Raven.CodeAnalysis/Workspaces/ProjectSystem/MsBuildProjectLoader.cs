using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis;

internal sealed class MsBuildProjectLoader(
    RavenProjectConventions conventions,
    MsBuildProjectEvaluationCache cache,
    MsBuildMetadataProjectGraph metadataGraph,
    IProjectMetadataProvider? provider,
    bool resolvePackages,
    bool allowRestore,
    bool? useHostReferences,
    string[] supportPaths,
    ProjectReferenceLoadMode loadMode,
    string defaultFramework,
    Func<string, MetadataReference[]> frameworkReferences,
    Func<string, EvaluatedProject, EvaluatedProject, string> buildPlugin)
{
    internal ProjectId Open(Workspace workspace, string projectFilePath, string? framework, string? configuration)
    {
        try
        {
            var state = new LoadState(workspace.CurrentSolution);
            foreach (var project in state.Solution.Projects)
            {
                if (!string.IsNullOrWhiteSpace(project.FilePath))
                    state.Existing.TryAdd(Path.GetFullPath(project.FilePath), project.Id);
            }

            var path = Path.GetFullPath(projectFilePath);
            if (state.Existing.TryGetValue(path, out var existing))
                return existing;

            var id = Load(state, path, cache.Evaluate(path, framework, configuration));
            workspace.TryApplyChanges(state.Solution);
            return id;
        }
        finally
        {
            cache.Clear();
        }
    }

    private sealed class LoadState(Solution solution)
    {
        internal Solution Solution { get; set; } = solution;
        internal Dictionary<string, ProjectId> Existing { get; } = new(StringComparer.OrdinalIgnoreCase);
        internal Dictionary<string, ProjectId> Loaded { get; } = new(StringComparer.OrdinalIgnoreCase);
        internal HashSet<string> Active { get; } = new(StringComparer.OrdinalIgnoreCase);
    }

    private ProjectId Load(LoadState state, string path, EvaluatedProject evaluation)
    {
        state.Active.Add(path);
        var target = LoadMetadata(path, evaluation);
        var id = ProjectId.CreateNew(state.Solution.Id);
        var solution = state.Solution.AddProject(id, evaluation.Name, path, evaluation.AssemblyName,
            target?.Options ?? evaluation.CompilationOptions, evaluation.DocumentationOptions, evaluation.ParseOptions);
        solution = solution.WithProjectInputs(id, evaluation.PackageVersion, evaluation.PackageReferences, evaluation.SdkSourcePaths);
        solution = solution.WithEmbeddedResources(id, evaluation.EmbeddedResources);
        solution = solution.WithTargetFramework(id, evaluation.TargetFramework);
        solution = solution.WithCompilerGeneratedFilesOutputPath(id, evaluation.CompilerGeneratedFilesOutputPath);
        foreach (var document in evaluation.Documents)
            solution = solution.AddDocument(DocumentId.CreateNew(id), document.Name, document.Text, document.FilePath);

        state.Solution = ProjectSystemGeneratedDocumentHelper.AddGeneratedPreludeDocument(
            solution, id, evaluation.GeneratedSourceDirectory, conventions.GetPreludeFileName(evaluation.Name), evaluation.PreludeOptions);

        var references = new List<MetadataReference>();
        if (target is null)
            AddHostReferences(state, id, path, evaluation, references);
        else
            references.AddRange(target.References);

        foreach (var dependency in evaluation.ProjectReferencePaths)
        {
            if (target is null && loadMode == ProjectReferenceLoadMode.Source)
            {
                if (state.Active.Contains(dependency))
                    throw new InvalidOperationException($"Cyclic project reference detected while opening '{dependency}'.");
                if (state.Loaded.TryGetValue(dependency, out var existing))
                {
                    state.Solution = state.Solution.AddProjectReference(id, new ProjectReference(existing));
                    continue;
                }
            }

            var child = cache.Evaluate(dependency, evaluation.TargetFramework, evaluation.Configuration);
            if (child.IsCompilerPlugin)
            {
                var output = buildPlugin(dependency, evaluation, child);
                state.Solution = state.Solution.AddMacroReference(id, MacroReference.CreateFromFile(output, dependency));
                if (target is null)
                    references.Add(MetadataReference.CreateFromFile(output));
                continue;
            }

            if (target is not null)
                continue;

            // A previously opened project can still be a compiler plugin for this consumer.
            if (loadMode == ProjectReferenceLoadMode.Source && state.Existing.TryGetValue(dependency, out var previous))
            {
                state.Solution = state.Solution.AddProjectReference(id, new ProjectReference(previous));
                continue;
            }

            var ravenProject = ProjectFileEvaluation.CanOpenProject(dependency);
            if (ravenProject && loadMode == ProjectReferenceLoadMode.Source)
            {
                var childId = Load(state, dependency, child);
                state.Solution = state.Solution.AddProjectReference(id, new ProjectReference(childId));
                continue;
            }

            var metadataPath = ravenProject ? child.OutputPath : MsBuildProjectEvaluator.TryResolveReferencedProjectOutputPath(
                dependency, evaluation.Configuration, evaluation.TargetFramework);
            if (!string.IsNullOrWhiteSpace(metadataPath) && File.Exists(metadataPath))
                references.Add(MetadataReference.CreateFromFile(metadataPath));
            else if (loadMode == ProjectReferenceLoadMode.Metadata)
                throw new FileNotFoundException(
                    $"The output for referenced project '{dependency}' was not found. Build project references before compiling '{path}'.",
                    metadataPath);
        }

        if (references.Count > 0)
            state.Solution = state.Solution.WithMetadataReferences(id, references);

        foreach (var analyzer in evaluation.AnalyzerReferencePaths)
            state.Solution = state.Solution.AddAnalyzerReference(id, new AnalyzerReference(ExtensionAssemblyLoader.LoadFromPath(analyzer)));

        foreach (var generator in evaluation.GeneratorReferencePaths)
            state.Solution = state.Solution.AddGeneratorReference(id, new GeneratorReference(ExtensionAssemblyLoader.LoadFromPath(generator)));

        state.Active.Remove(path);
        state.Loaded.Add(path, id);
        return id;
    }

    private ProjectMetadataConfiguration? LoadMetadata(string path, EvaluatedProject evaluation)
    {
        var format = evaluation.TargetProperties.GetValueOrDefault("RavenMetadataFormat");
        if (string.IsNullOrEmpty(format) || string.Equals(format, "CLI", StringComparison.OrdinalIgnoreCase))
            return null;

        if (provider is null || !string.Equals(provider.MetadataFormat, format, StringComparison.OrdinalIgnoreCase))
            throw new NotSupportedException($"Project metadata format '{format}' requires a matching host adapter.");

        return provider.Load(path, evaluation.AssemblyName, evaluation.CompilationOptions, evaluation.TargetProperties,
            metadataGraph.GetReferences(path, evaluation));
    }

    private void AddHostReferences(LoadState state, ProjectId id, string path,
        EvaluatedProject evaluation, List<MetadataReference> references)
    {
        state.Solution = ProjectSystemGeneratedDocumentHelper.AddGeneratedTargetFrameworkAttributeDocumentIfNeeded(
            state.Solution, id, evaluation.GeneratedSourceDirectory,
            conventions.GetTargetFrameworkAttributeFileName(evaluation.Name), evaluation.TargetFramework);
        var framework = evaluation.TargetFramework ?? defaultFramework;
        var explicitCore = evaluation.CompilationOptions.MetadataImportOptions is not null;
        // The desktop assets select both the base and profile packs. There is
        // no Microsoft.NETCore.App.Ref directory named netX.Y-windows.
        var desktopPacks = resolvePackages && framework.Contains("-windows", StringComparison.OrdinalIgnoreCase) &&
            evaluation.FrameworkReferences.Any(static item => item.Name is "Microsoft.WindowsDesktop.App"
                or "Microsoft.WindowsDesktop.App.WindowsForms" or "Microsoft.WindowsDesktop.App.WPF");
        if (!explicitCore && !desktopPacks)
        {
            if (useHostReferences ?? evaluation.UseHostFrameworkReferences)
            {
                references.AddRange(frameworkReferences(framework));
            }
            else if (useHostReferences is null && evaluation.HasNetCoreReference &&
                evaluation.CompilationOptions.TargetPlatform == TargetPlatform.DotNet)
            {
                // MSBuild passes the SDK pack via ReferencePath. Design-time evaluation
                // sees the FrameworkReference but does not execute ResolveReferences.
                var baseTfm = framework.Split('-')[0];
                foreach (var file in ReferenceAssemblyPaths.GetReferenceAssemblyPaths(targetFramework: baseTfm))
                    references.Add(MetadataReference.CreateFromFile(file));
            }
        }

        foreach (var reference in evaluation.MetadataReferencePaths)
            references.Add(MetadataReference.CreateFromFile(reference));

        var supportNames = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        if (!explicitCore && supportPaths.Length > 0)
        {
            var names = evaluation.MetadataReferencePaths.Select(Path.GetFileNameWithoutExtension).ToHashSet(StringComparer.OrdinalIgnoreCase);
            foreach (var support in supportPaths)
            {
                var name = Path.GetFileNameWithoutExtension(support);
                if (string.Equals(name, evaluation.AssemblyName, StringComparison.OrdinalIgnoreCase) || !names.Add(name))
                    continue;

                supportNames.Add(name);
                references.Add(MetadataReference.CreateFromFile(support));
            }
        }

        if (!resolvePackages)
            return;

        var packages = NuGetPackageResolver.ResolveReferences(path, framework, evaluation.PackageReferences,
            evaluation.FrameworkReferences, allowRestore, evaluation.EnableWindowsTargeting);
        // Compiler support assemblies take precedence in nested plugin projects too.
        foreach (var reference in packages.MetadataReferences)
        {
            if (reference is PortableExecutableReference pe && supportNames.Contains(Path.GetFileNameWithoutExtension(pe.FilePath)))
                continue;

            references.Add(reference);
        }

        foreach (var macro in packages.MacroReferences)
        {
            if (!supportNames.Contains(Path.GetFileNameWithoutExtension(macro.Display)))
                state.Solution = state.Solution.AddMacroReference(id, macro);
        }

        foreach (var analyzer in packages.AnalyzerReferencePaths)
            state.Solution = state.Solution.AddAnalyzerReference(id, new AnalyzerReference(ExtensionAssemblyLoader.LoadFromPath(analyzer)));
    }
}
