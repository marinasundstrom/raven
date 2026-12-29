using System.Collections.Concurrent;
using System.Reflection;
using System.Runtime.Loader;

namespace Raven.CodeAnalysis;

internal static class ExtensionAssemblyLoader
{
    private static readonly ConcurrentDictionary<string, Lazy<Assembly>> s_assemblies =
        new(StringComparer.OrdinalIgnoreCase);

    public static Assembly LoadFromPath(string path)
    {
        ArgumentException.ThrowIfNullOrWhiteSpace(path);

        var fullPath = Path.GetFullPath(path);
        var entry = s_assemblies.GetOrAdd(
            fullPath,
            static assemblyPath => new Lazy<Assembly>(
                () => new ExtensionLoadContext(assemblyPath).LoadExtension(),
                LazyThreadSafetyMode.ExecutionAndPublication));
        try
        {
            return entry.Value;
        }
        catch
        {
            // A concurrent retry may have already installed a new entry.
            s_assemblies.TryRemove(new KeyValuePair<string, Lazy<Assembly>>(fullPath, entry));
            throw;
        }
    }

    private sealed class ExtensionLoadContext(string extensionPath)
        : AssemblyLoadContext($"Raven extension: {extensionPath}", isCollectible: false)
    {
        private static readonly Assembly s_codeAnalysisAssembly = typeof(Compilation).Assembly;
        private static readonly string? s_codeAnalysisAssemblyName = s_codeAnalysisAssembly.GetName().Name;
        private readonly AssemblyDependencyResolver _resolver = new(extensionPath);

        public Assembly LoadExtension() => LoadFromAssemblyPath(extensionPath);

        protected override Assembly? Load(AssemblyName assemblyName)
        {
            if (string.Equals(assemblyName.Name, s_codeAnalysisAssemblyName, StringComparison.OrdinalIgnoreCase))
                return s_codeAnalysisAssembly;

            var dependencyPath = _resolver.ResolveAssemblyToPath(assemblyName);
            return dependencyPath is null
                ? null
                : LoadFromAssemblyPath(dependencyPath);
        }
    }
}
