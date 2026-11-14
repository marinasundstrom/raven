using System.Collections.Generic;
using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

// Host registration remains separate from metadata session and symbol ownership.
internal interface DotNetMetadataHost
{
    IEnumerable<string> GetHostMetadataAssemblyPaths();

    void RegisterSharedMetadataAssemblyPath(string name, string path);

    void RegisterMetadataAssemblyPath(string name, string path);

    string? GetRegisteredMetadataAssemblyPath(string name);

    void RegisterRuntimeAssembly(Assembly assembly, string? explicitPath = null);
}
