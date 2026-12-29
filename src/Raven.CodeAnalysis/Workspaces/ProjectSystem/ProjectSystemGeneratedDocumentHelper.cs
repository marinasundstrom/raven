using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal static class ProjectSystemGeneratedDocumentHelper
{
    private static readonly string[] s_standardPreludeImports =
    [
        "System.*",
        "System.Collections.*",
        "System.Collections.Generic.*",
        "System.IO.*",
        "System.Linq.*",
        "System.Net.Http.*",
        "System.Threading.*",
        "System.Threading.Tasks.*",
        "System.Result.*",
        OptionalFacts.QualifiedTypeName + ".*"
    ];

    public static Solution AddGeneratedPreludeDocument(
        Solution solution,
        ProjectId projectId,
        string generatedDirectory,
        string generatedName,
        ProjectPreludeOptions options)
    {
        if (solution.GetProject(projectId) is null)
            return solution;

        var importLines = options.GenerateLegacyStandardImports
            ? s_standardPreludeImports.ToList()
            : [];
        var aliasLines = new List<string>();

        foreach (var import in options.Imports)
        {
            if (string.IsNullOrWhiteSpace(import.Include))
                continue;

            var include = import.Include.Trim();
            if (!string.IsNullOrWhiteSpace(import.Alias))
            {
                aliasLines.Add($"alias {import.Alias.Trim()} = {include}");
                continue;
            }

            // Namespace and static imports both use Raven's wildcard syntax.
            importLines.Add(include.EndsWith(".*", StringComparison.Ordinal) ? include : include + ".*");
        }

        if (importLines.Count == 0 && aliasLines.Count == 0)
            return solution;

        var sourceLines = new List<string>();
        if (importLines.Count > 0)
        {
            sourceLines.Add("global {");
            foreach (var name in importLines.Distinct(StringComparer.Ordinal))
                sourceLines.Add($"    import {name}");
            sourceLines.Add("}");
        }

        if (aliasLines.Count > 0)
        {
            if (sourceLines.Count > 0)
                sourceLines.Add(string.Empty);

            sourceLines.AddRange(aliasLines);
        }

        sourceLines.Add(string.Empty);
        return AddGeneratedDocument(solution, projectId, generatedDirectory, generatedName,
            string.Join(Environment.NewLine, sourceLines));
    }

    public static Solution AddGeneratedTargetFrameworkAttributeDocumentIfNeeded(
        Solution solution,
        ProjectId projectId,
        string generatedDirectory,
        string generatedName,
        string? targetFramework)
    {
        if (!TargetFrameworkMoniker.TryParse(targetFramework, out var tfm) || tfm is null)
            return solution;

        var project = solution.GetProject(projectId);
        if (project is null || project.CompilationOptions?.MetadataImportOptions is not null
            || ContainsAssemblyTargetFrameworkAttribute(project))
            return solution;

        var frameworkString = tfm.ToFrameworkString();
        var generatedSource = string.Join(
            Environment.NewLine,
            "import System.Runtime.Versioning.*",
            string.Empty,
            $"[assembly: TargetFramework(\"{EscapeRavenString(frameworkString)}\")]",
            string.Empty);

        return AddGeneratedDocument(solution, projectId, generatedDirectory, generatedName, generatedSource);
    }

    private static Solution AddGeneratedDocument(Solution solution, ProjectId projectId, string generatedDirectory,
        string generatedName, string generatedSource)
    {
        Directory.CreateDirectory(generatedDirectory);

        var generatedPath = Path.Combine(generatedDirectory, generatedName);
        File.WriteAllText(generatedPath, generatedSource);

        var generatedId = DocumentId.CreateNew(projectId);
        return solution.AddDocument(generatedId, generatedName, SourceText.From(generatedSource), generatedPath);
    }

    private static bool ContainsAssemblyTargetFrameworkAttribute(Project project)
    {
        foreach (var document in project.Documents)
        {
            if (document.SyntaxTree is not { } tree)
                continue;

            foreach (var attributeList in tree.GetRoot().AttributeLists)
            {
                if (!string.Equals(attributeList.Target?.Identifier.ValueText, "assembly", StringComparison.OrdinalIgnoreCase))
                    continue;

                foreach (var attribute in attributeList.Attributes)
                {
                    var name = attribute.Name.ToString();
                    if (name.Equals("TargetFramework", StringComparison.OrdinalIgnoreCase) ||
                        name.Equals("TargetFrameworkAttribute", StringComparison.OrdinalIgnoreCase) ||
                        name.EndsWith(".TargetFramework", StringComparison.OrdinalIgnoreCase) ||
                        name.EndsWith(".TargetFrameworkAttribute", StringComparison.OrdinalIgnoreCase))
                    {
                        return true;
                    }
                }
            }
        }

        return false;
    }

    private static string EscapeRavenString(string value)
        => value.Replace("\\", "\\\\", StringComparison.Ordinal).Replace("\"", "\\\"", StringComparison.Ordinal);
}

internal sealed record ProjectPreludeOptions(
    bool GenerateLegacyStandardImports,
    ImmutableArray<ProjectPreludeImportInfo> Imports)
{
    public static ProjectPreludeOptions Default { get; } = new(true, ImmutableArray<ProjectPreludeImportInfo>.Empty);
}

internal readonly record struct ProjectPreludeImportInfo(
    string Include,
    bool Static,
    string? Alias);
