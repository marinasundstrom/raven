using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis;

internal static class MsBuildCompilerPluginBuilder
{
    internal static string BuildRaven(string projectFilePath, MsBuildProjectEvaluationResult evaluation,
        string defaultFramework, Func<string, Project> openProject)
    {
        var framework = evaluation.TargetFramework ?? defaultFramework;
        var outputPath = GetOutputPath(projectFilePath, evaluation, framework);
        if (!NeedsRebuild(projectFilePath, outputPath, MsBuildMetadataProjectGraph.GetCompilerPluginRebuildInputs(evaluation)))
            return outputPath;

        Directory.CreateDirectory(Path.GetDirectoryName(outputPath)!);
        var project = PrepareProject(openProject(framework));
        var compilation = project.Solution.Workspace!.GetCompilation(project);
        var pdbPath = Path.ChangeExtension(outputPath, ".pdb");
        var suffix = "." + Guid.NewGuid().ToString("N") + ".tmp";
        var tempPePath = outputPath + suffix;
        var tempPdbPath = pdbPath + suffix;
        try
        {
            var result = Emit(compilation, tempPePath, tempPdbPath);
            if (!result.Success)
            {
                var diagnostics = string.Join(Environment.NewLine, result.Diagnostics.Select(static diagnostic => diagnostic.ToString()));
                throw new InvalidOperationException($"Failed to build macro project '{projectFilePath}'.{Environment.NewLine}{diagnostics}");
            }

            File.Move(tempPdbPath, pdbPath, overwrite: true);
            File.Move(tempPePath, outputPath, overwrite: true);
            return outputPath;
        }
        finally
        {
            File.Delete(tempPePath);
            File.Delete(tempPdbPath);
        }
    }

    private static EmitResult Emit(Compilation compilation, string image, string symbols)
    {
        using var pe = File.Create(image);
        using var pdb = File.Create(symbols);
        return compilation.Emit(pe, pdb);
    }

    internal static string GetOutputPath(string path, MsBuildProjectEvaluationResult evaluation, string framework)
        => evaluation.TargetFramework == framework ? evaluation.OutputPath
            : MsBuildProjectOutputResolver.ResolveProjectOutputPath(path, framework, RavenProjectConventions.Default, evaluation.Configuration);

    internal static Project PrepareProject(Project project)
    {
        if (project.MacroReferences.Count == 0)
            return project;

        var retained = ProjectContainsMacroApplications(project)
            ? project.MacroReferences.Where(IsLoadableMacroReference).ToArray()
            : [];
        if (retained.Length == project.MacroReferences.Count)
            return project;

        var excluded = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        foreach (var reference in project.MacroReferences)
        {
            if (Path.IsPathFullyQualified(reference.Display))
                excluded.Add(Path.GetFullPath(reference.Display));
        }

        foreach (var reference in retained)
        {
            if (Path.IsPathFullyQualified(reference.Display))
                excluded.Remove(Path.GetFullPath(reference.Display));
        }

        var solution = project.Solution.WithMacroReferences(project.Id, retained);
        if (excluded.Count > 0)
        {
            var references = project.MetadataReferences.Where(reference =>
                reference is not PortableExecutableReference { FilePath: { } path } || !excluded.Contains(Path.GetFullPath(path)));
            solution = solution.WithMetadataReferences(project.Id, references);
        }

        return solution.GetProject(project.Id)!;
    }

    private static bool IsLoadableMacroReference(MacroReference reference)
    {
        try
        {
            _ = reference.Macros;
            return true;
        }
        catch
        {
            return false;
        }
    }

    private static bool ProjectContainsMacroApplications(Project project)
    {
        foreach (var document in project.Documents)
        {
            var tree = document.GetSyntaxTreeAsync().GetAwaiter().GetResult();
            if (tree?.GetRoot().DescendantNodes().Any(static node =>
                    node is FreestandingMacroExpressionSyntax or FreestandingMacroMemberDeclarationSyntax or FreestandingMacroDeclarationSyntax ||
                    node is AttributeListSyntax { HashToken.Kind: not SyntaxKind.None }) == true)
            {
                return true;
            }
        }

        return false;
    }

    internal static string BuildManaged(
        string projectFilePath,
        MsBuildProjectEvaluationResult evaluation)
    {
        var startInfo = new ProcessStartInfo
        {
            FileName = "dotnet",
            RedirectStandardError = true,
            RedirectStandardOutput = true,
            UseShellExecute = false,
            WorkingDirectory = Path.GetDirectoryName(projectFilePath) ?? Environment.CurrentDirectory
        };
        startInfo.ArgumentList.Add("build");
        startInfo.ArgumentList.Add(projectFilePath);
        startInfo.ArgumentList.Add("--configuration");
        startInfo.ArgumentList.Add(evaluation.Configuration);
        if (!string.IsNullOrWhiteSpace(evaluation.TargetFramework))
        {
            startInfo.ArgumentList.Add("--framework");
            startInfo.ArgumentList.Add(evaluation.TargetFramework);
        }
        startInfo.ArgumentList.Add("--nologo");
        startInfo.ArgumentList.Add("--verbosity");
        startInfo.ArgumentList.Add("quiet");
        startInfo.ArgumentList.Add("/property:WarningLevel=0");

        NuGetPackageResolver.ClearInheritedMsBuildEnvironment(startInfo);
        using var process = Process.Start(startInfo)
            ?? throw new InvalidOperationException($"Failed to start a build for compiler-plugin project '{projectFilePath}'.");
        var standardOutput = process.StandardOutput.ReadToEndAsync();
        var standardError = process.StandardError.ReadToEndAsync();
        process.WaitForExit();
        var output = standardOutput.GetAwaiter().GetResult();
        var error = standardError.GetAwaiter().GetResult();

        if (process.ExitCode != 0)
        {
            var buildOutput = string.Join(
                Environment.NewLine,
                new[] { output, error }.Where(static text => !string.IsNullOrWhiteSpace(text)));
            throw new InvalidOperationException(
                $"Failed to build compiler-plugin project '{projectFilePath}'.{Environment.NewLine}{buildOutput}");
        }

        var outputPath = MsBuildProjectEvaluator.TryResolveReferencedProjectOutputPath(
            projectFilePath,
            evaluation.Configuration,
            evaluation.TargetFramework);
        if (string.IsNullOrWhiteSpace(outputPath) || !File.Exists(outputPath))
        {
            throw new FileNotFoundException(
                $"Could not resolve compiler-plugin assembly output for project '{projectFilePath}'.",
                projectFilePath);
        }

        return outputPath;
    }

    internal static bool NeedsRebuild(string projectFilePath, string outputPath, IEnumerable<string?> sourcePaths)
    {
        var outputInfo = new FileInfo(outputPath);
        if (!outputInfo.Exists || outputInfo.Length == 0)
            return true;

        var outputWriteTime = outputInfo.LastWriteTimeUtc;
        if (File.GetLastWriteTimeUtc(projectFilePath) > outputWriteTime)
            return true;

        foreach (var sourcePath in sourcePaths)
        {
            if (string.IsNullOrWhiteSpace(sourcePath) || !File.Exists(sourcePath))
                continue;

            if (File.GetLastWriteTimeUtc(sourcePath) > outputWriteTime)
                return true;
        }

        return false;
    }
}
