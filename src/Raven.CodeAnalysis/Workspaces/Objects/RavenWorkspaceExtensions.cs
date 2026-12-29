using System;

namespace Raven.CodeAnalysis;

/// <summary>
/// Extensions for converting workspaces to <see cref="RavenWorkspace"/>.
/// </summary>
public static class RavenWorkspaceExtensions
{
    public static RavenWorkspace ToRavenWorkspace(this AdhocWorkspace workspace, string? sdkVersion = null, string? targetFramework = null)
    {
        if (workspace is null) throw new ArgumentNullException(nameof(workspace));
        var raven = RavenWorkspace.Create(sdkVersion, targetFramework);
        raven.OpenSolution(workspace.CurrentSolution.WithWorkspace(raven));
        return raven;
    }
}
