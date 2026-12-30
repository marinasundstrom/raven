using System;
using System.IO;

namespace Raven.CodeAnalysis.Tests;

internal static class TestRepository
{
    internal static string Root { get; } = FindRoot();

    private static string FindRoot()
    {
        for (var directory = new DirectoryInfo(AppContext.BaseDirectory); directory is not null; directory = directory.Parent)
        {
            if (File.Exists(Path.Combine(directory.FullName, "Raven.sln")))
                return directory.FullName;
        }

        throw new DirectoryNotFoundException($"Could not locate Raven.sln above {AppContext.BaseDirectory}.");
    }
}
