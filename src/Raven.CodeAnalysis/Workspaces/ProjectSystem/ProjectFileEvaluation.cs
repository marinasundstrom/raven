using System.Collections.Immutable;

using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

/// <summary>Resolves the selected SDK and exact package declarations into workspace inputs.</summary>
public interface IProjectSdkResolver
{
    ProjectSdkInputs ResolveSdk(string projectFilePath, IReadOnlyList<PackageReferenceInfo> dependencies);
}

public sealed record ProjectSdkInputs(ImmutableDictionary<string, string> Properties,
    ImmutableArray<string> References, ImmutableArray<string> Sources, ImmutableArray<string> ConfigurationFiles);

internal static class ProjectFileEvaluation
{
    internal static bool CanOpenProject(string path) => TomlProjectReader.IsToml(path)
        ? TomlProjectReader.CanOpen(path) : MsBuildProjectEvaluator.CanOpenProject(path);

    internal static EvaluatedProject Read(string path, RavenProjectConventions conventions,
        string? framework, string? configuration, IProjectMetadataProvider? provider)
    {
        EvaluatedProject project;
        if (TomlProjectReader.IsToml(path))
            project = TomlProjectReader.Read(path, conventions, framework, configuration);
        else
        {
            MsBuildLocatorRegistration.EnsureRegistered();
            project = MsBuildProjectEvaluator.Evaluate(path, conventions, framework, configuration);
        }

        var format = project.TargetProperties.GetValueOrDefault("RavenMetadataFormat");
        var useSdk = bool.TryParse(project.TargetProperties.GetValueOrDefault("RavenUseProjectSdk"), out var enabled) && enabled;
        if (!useSdk && (string.IsNullOrEmpty(format) || format.Equals("CLI", StringComparison.OrdinalIgnoreCase) || project.PackageReferences.IsEmpty))
            return project;

        if (provider is not IProjectSdkResolver resolver || !string.Equals(format, provider.MetadataFormat, StringComparison.OrdinalIgnoreCase))
            throw new NotSupportedException($"Project '{path}' requires a {format} SDK resolver for its dependencies.");

        var sdk = resolver.ResolveSdk(path, project.PackageReferences);
        var directory = Path.GetDirectoryName(path)!;
        foreach (var (key, value) in sdk.Properties)
        {
            if (project.TargetProperties.TryGetValue(key, out var existing) && existing != value &&
                !(Path.IsPathFullyQualified(value) && Path.GetFullPath(existing, directory) == value))
                throw new InvalidDataException($"Project '{path}' conflicts with the selected SDK for {key}.");
        }
        var documents = project.Documents.ToBuilder();
        var paths = project.Documents.Select(document => document.FilePath).ToHashSet(StringComparer.Ordinal);
        foreach (var source in sdk.Sources)
            if (paths.Add(source))
                documents.Add(ReadDocument(source));

        return project with
        {
            Documents = documents.ToImmutable(),
            TargetProperties = project.TargetProperties.SetItems(sdk.Properties),
            MetadataReferencePaths = project.MetadataReferencePaths.AddRange(sdk.References.Except(project.MetadataReferencePaths)),
            SdkResolved = true,
            SdkSourcePaths = sdk.Sources,
            SdkInputPaths = [.. sdk.ConfigurationFiles, .. sdk.Sources]
        };
    }

    internal static DocumentInfo ReadDocument(string path) => DocumentInfo.Create(
        DocumentId.CreateNew(ProjectId.CreateNew(SolutionId.CreateNew())), Path.GetFileName(path),
        SourceText.From(File.ReadAllText(path)), path);
}
