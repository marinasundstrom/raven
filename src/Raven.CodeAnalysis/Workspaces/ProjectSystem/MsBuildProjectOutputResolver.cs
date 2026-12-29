using System;

namespace Raven.CodeAnalysis;

public static class MsBuildProjectOutputResolver
{
    public static string ResolveProjectOutputPath(
        string projectFilePath,
        string? requestedTargetFramework = null,
        RavenProjectConventions? conventions = null,
        string? requestedConfiguration = null)
        => Evaluate(projectFilePath, requestedTargetFramework, conventions, requestedConfiguration).OutputPath;

    public static string ResolveProjectOutputDirectory(
        string projectFilePath,
        string? requestedTargetFramework = null,
        RavenProjectConventions? conventions = null,
        string? requestedConfiguration = null)
        => Evaluate(projectFilePath, requestedTargetFramework, conventions, requestedConfiguration).OutputDirectory;

    private static MsBuildProjectEvaluationResult Evaluate(string projectFilePath, string? requestedTargetFramework,
        RavenProjectConventions? conventions, string? requestedConfiguration)
    {
        if (string.IsNullOrWhiteSpace(projectFilePath))
            throw new ArgumentException("Project file path is required.", nameof(projectFilePath));

        MsBuildLocatorRegistration.EnsureRegistered();

        return MsBuildProjectEvaluator.Evaluate(
            projectFilePath,
            conventions ?? RavenProjectConventions.Default,
            requestedTargetFramework,
            requestedConfiguration);
    }
}
