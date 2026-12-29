using System;
using System.IO;

namespace Raven.CodeAnalysis.Tests.Macros;

internal static class MacroTestSources
{
    internal static string ProjectDirectory { get; } = FindProjectDirectory();

    private static string FindProjectDirectory()
    {
        for (var directory = new DirectoryInfo(AppContext.BaseDirectory); directory is not null; directory = directory.Parent)
        {
            if (File.Exists(Path.Combine(directory.FullName, "Raven.sln")))
                return Path.Combine(directory.FullName, "samples", "projects");
        }

        throw new DirectoryNotFoundException($"Could not locate Raven.sln above {AppContext.BaseDirectory}.");
    }
}
