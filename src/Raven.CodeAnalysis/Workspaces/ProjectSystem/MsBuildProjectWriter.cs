using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Xml.Linq;

using Microsoft.Build.Globbing;

namespace Raven.CodeAnalysis;

internal static class MsBuildProjectWriter
{
    internal static void Save(Project project, string filePath, bool preserveReferences)
    {
        ArgumentNullException.ThrowIfNull(project);
        ArgumentException.ThrowIfNullOrWhiteSpace(filePath);

        var fullPath = Path.GetFullPath(filePath);
        var directory = Path.GetDirectoryName(fullPath) ?? Environment.CurrentDirectory;
        Directory.CreateDirectory(directory);
        var document = File.Exists(fullPath)
            ? XDocument.Load(fullPath, LoadOptions.PreserveWhitespace)
            : new XDocument();
        var root = document.Root;
        if (root is null)
        {
            root = new XElement("Project");
            document.Add(root);
        }

        var explicitItems = UsesExplicitCompileItems(root);
        var sources = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        foreach (var source in project.Documents)
        {
            if (!ShouldPersistDocument(source) || project.Info.SdkSourcePaths.Contains(source.FilePath))
                continue;

            var path = source.FilePath;
            if (string.IsNullOrWhiteSpace(path))
                path = RavenFileExtensions.HasRavenExtension(source.Name) ? source.Name : source.Name + RavenFileExtensions.Raven;

            path = Path.GetFullPath(path, directory);
            Directory.CreateDirectory(Path.GetDirectoryName(path)!);
            File.WriteAllText(path, source.Text.ToString());
            if (explicitItems)
                sources.Add(Path.GetRelativePath(directory, path));
        }

        WriteProperties(root, project);
        if (explicitItems)
            RewriteItems(root, directory, "Compile", sources, null, false);

        var references = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        foreach (var reference in project.ProjectReferences)
        {
            if (project.Solution.GetProject(reference.ProjectId)?.FilePath is { Length: > 0 } path)
                references.Add(Path.GetRelativePath(directory, path));
        }

        foreach (var macro in project.MacroReferences)
        {
            if (!string.IsNullOrWhiteSpace(macro.SourceProjectFilePath))
                references.Add(Path.GetRelativePath(directory, macro.SourceProjectFilePath));
        }

        RewriteItems(root, directory, "ProjectReference", references, project.Solution.Services.ProjectSystemService, preserveReferences);
        document.Save(fullPath);
    }

    private static bool ShouldPersistDocument(Document document)
    {
        if (!RavenFileExtensions.HasRavenExtension(document.Name) &&
            (document.FilePath is null || !RavenFileExtensions.HasRavenExtension(document.FilePath)))
        {
            return false;
        }

        if (string.IsNullOrWhiteSpace(document.FilePath))
            return true;

        var filePath = document.FilePath!;
        var matchesGeneratedDocument = RavenFileExtensions.All.Any(
            ext => filePath.EndsWith($".TargetFrameworkAttribute.g{ext}", StringComparison.OrdinalIgnoreCase) ||
                   filePath.EndsWith($".Prelude.g{ext}", StringComparison.OrdinalIgnoreCase));
        if (!matchesGeneratedDocument)
            return true;

        var normalizedPath = filePath.Replace('\\', '/');
        var segments = normalizedPath.Split('/', StringSplitOptions.RemoveEmptyEntries);
        return !segments.Any(segment => segment.Equals("obj", StringComparison.OrdinalIgnoreCase));
    }

    private static void RemoveGlobMatches(string directory, XElement item, HashSet<string> pending)
    {
        var glob = MSBuildGlob.Parse(directory, item.Attribute("Include")!.Value);
        var excludes = ((string?)item.Attribute("Exclude") ?? "")
            .Split(';', StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries)
            .Select(pattern => MSBuildGlob.Parse(directory, pattern)).ToArray();
        pending.RemoveWhere(path => glob.IsMatch(path) && !excludes.Any(exclude => exclude.IsMatch(path)));
    }

    private static bool UsesExplicitCompileItems(XElement root)
    {
        var value = root.Descendants()
            .LastOrDefault(static element => string.Equals(element.Name.LocalName, "EnableDefaultCompileItems", StringComparison.OrdinalIgnoreCase))?.Value;
        return bool.TryParse(value, out var enabled) && !enabled;
    }

    private static void RewriteItems(XElement root, string directory, string kind, HashSet<string> pending,
        IProjectSystemService? service, bool preserveReferences)
    {
        var ns = root.Name.Namespace;
        List<XElement>? globs = null;
        foreach (var group in root.Elements(ns + "ItemGroup"))
        {
            foreach (var item in group.Elements(ns + kind).ToArray())
            {
                var include = (string?)item.Attribute("Include");
                if (string.IsNullOrWhiteSpace(include) || include.Contains("$("))
                    continue;

                if (include.Contains('*') || include.Contains('?'))
                {
                    (globs ??= []).Add(item);
                    continue;
                }

                var path = Path.GetFullPath(include.Replace('\\', Path.DirectorySeparatorChar), directory);
                if (pending.Remove(Path.GetRelativePath(directory, path)))
                    continue;

                if (group.Attribute("Condition") is not null || item.Attribute("Condition") is not null)
                    continue;

                if (kind == "Compile" ? RavenFileExtensions.HasRavenExtension(include) :
                    !preserveReferences && service?.CanOpenProject(path) == true &&
                    !string.Equals((string?)item.Attribute("ReferenceOutputAssembly") ?? (string?)item.Element(ns + "ReferenceOutputAssembly"),
                        "false", StringComparison.OrdinalIgnoreCase))
                    item.Remove();
            }
        }

        if (globs is not null && pending.Count > 0)
        {
            MsBuildLocatorRegistration.EnsureRegistered();
            foreach (var item in globs)
                RemoveGlobMatches(directory, item, pending);
        }

        if (pending.Count == 0)
            return;

        var added = new XElement(ns + "ItemGroup");
        foreach (var path in pending.OrderBy(static path => path, StringComparer.OrdinalIgnoreCase))
            added.Add(new XElement(ns + kind, new XAttribute("Include", path)));
        root.Add(added);
    }

    private static string Boolean(bool value) => value ? "true" : "false";

    private static void WriteProperties(XElement root, Project project)
    {
        var options = project.CompilationOptions;
        var docs = project.DocumentationOptions;
        var values = new Dictionary<string, string?>(StringComparer.OrdinalIgnoreCase)
        {
            ["AssemblyName"] = project.AssemblyName,
            ["TargetFramework"] = project.TargetFramework,
            ["RavenTargetPlatform"] = (options?.TargetPlatform ?? TargetPlatform.DotNet).ToString(),
            ["OutputType"] = options?.OutputKind == OutputKind.DynamicallyLinkedLibrary ? "Library" : "Exe",
            ["AllowUnsafeBlocks"] = Boolean(options?.AllowUnsafe ?? false),
            ["RavenAllowGlobalStatements"] = Boolean(options?.AllowGlobalStatements ?? true),
            ["RavenAllowNamespaceMembers"] = Boolean(options?.AllowNamespaceMembers ?? true),
            ["RavenAllowNamespaceMemberImports"] = Boolean(options?.AllowNamespaceMemberImports ?? true),
            ["RavenFrameworkProjections"] = (options?.FrameworkProjectionMode ?? FrameworkProjectionMode.Standard).ToString(),
            ["RavenAllowNullableValueTypes"] = Boolean(options?.AllowNullableValueTypes ?? true),
            ["EnableIsNotNullNarrowing"] = Boolean(options?.EnableIsNotNullNarrowing ?? false),
            ["RavenRunAnalyzers"] = Boolean(options?.RunAnalyzers ?? true),
            ["RavenDisabledAnalyzers"] = options is not null && !options.DisabledAnalyzers.IsEmpty
                ? AnalyzerOptionUtilities.FormatAnalyzerNameSet(options.DisabledAnalyzers) : null,
            ["RavenEnabledAnalyzers"] = options is not null && !options.EnabledAnalyzers.IsEmpty
                ? AnalyzerOptionUtilities.FormatAnalyzerNameSet(options.EnabledAnalyzers) : null,
            ["RavenReturnedValueHandlingMode"] = options?.ReturnedValueHandlingModeConfigured == true
                ? ReturnedValueHandlingOptions.ToProjectFileValue(options.ReturnedValueHandlingMode) : null,
            ["GenerateDocumentationFile"] = Boolean(docs?.GenerateXmlDocumentation ?? false),
            ["GenerateMarkdownDocumentationFile"] = Boolean(docs?.GenerateMarkdownDocumentation ?? false),
            ["GenerateXmlDocumentationFromMarkdownComments"] = Boolean(docs?.GenerateXmlDocumentationFromMarkdownComments ?? false),
            ["DocumentationFile"] = docs?.XmlDocumentationFile,
            ["MarkdownDocumentationOutputPath"] = docs?.MarkdownDocumentationOutputPath,
            ["EnableNullFlowAnalysis"] = null,
            ["RavenEnableNullFlowAnalysis"] = null,
            ["RavenReturnedValueHandling"] = null,
            ["MembersPublicByDefault"] = null,
            ["RavenMembersPublicByDefault"] = null
        };

        var ns = root.Name.Namespace;
        XElement? destination = null;
        foreach (var group in root.Elements(ns + "PropertyGroup").Reverse())
        {
            if (group.Attribute("Condition") is not null)
                continue;

            destination ??= group;
            foreach (var property in group.Elements().Reverse())
            {
                var name = property.Name.LocalName;
                if (property.Attribute("Condition") is not null || !values.TryGetValue(name, out var value))
                    continue;

                if (string.IsNullOrWhiteSpace(value))
                    property.Remove();
                else
                {
                    property.Value = value;
                    values.Remove(name);
                }
            }
        }

        if (destination is null)
        {
            destination = new XElement(ns + "PropertyGroup");
            root.AddFirst(destination);
        }

        foreach (var pair in values)
        {
            if (!string.IsNullOrWhiteSpace(pair.Value))
                destination.Add(new XElement(ns + pair.Key, pair.Value));
        }
    }
}
