using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Reflection;
using System.Runtime.CompilerServices;
using System.Runtime.Loader;
using System.Threading;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Targets;

// Host execution services, owned by one compilation's .NET target. Only the
// existing process-wide assembly/path caches are shared; no semantic symbols or
// compilation references are retained here.
internal sealed class DotNetHostRuntime : DotNetMetadataHost
{
    IEnumerable<string> DotNetMetadataHost.GetHostMetadataAssemblyPaths() => GetHostMetadataAssemblyPaths();

    void DotNetMetadataHost.RegisterSharedMetadataAssemblyPath(string name, string path) => RegisterSharedMetadataAssemblyPath(name, path);

    void DotNetMetadataHost.RegisterMetadataAssemblyPath(string name, string path) => RegisterMetadataAssemblyPath(name, path);

    string? DotNetMetadataHost.GetRegisteredMetadataAssemblyPath(string name) => GetRegisteredMetadataAssemblyPath(name);

    void DotNetMetadataHost.RegisterRuntimeAssembly(Assembly assembly, string? explicitPath) => RegisterRuntimeAssembly(assembly, explicitPath);

    private readonly ConcurrentDictionary<string, string> _assemblyPathMap = new(StringComparer.OrdinalIgnoreCase);
    private readonly ConcurrentDictionary<Assembly, Assembly> _metadataToRuntimeAssemblyMap = new();
    private readonly ConcurrentDictionary<string, Assembly> _runtimeAssemblyCache = new(StringComparer.OrdinalIgnoreCase);
    private static readonly ConcurrentDictionary<string, string> s_globalAssemblyPathMap = new(StringComparer.OrdinalIgnoreCase);
    private static readonly ConcurrentDictionary<string, Assembly> s_globalRuntimeAssemblyCache = new(StringComparer.OrdinalIgnoreCase);
    private static readonly Lazy<ImmutableArray<string>> s_platformNames =
        new(ReadPlatformNames, LazyThreadSafetyMode.ExecutionAndPublication);
    private bool _trustedPlatformAssembliesCached;

    internal Assembly RuntimeCoreAssembly => typeof(object).Assembly;

    internal IEnumerable<string> GetHostMetadataAssemblyPaths()
    {
        EnsureTrustedPlatformAssembliesCached();
        return _assemblyPathMap.Values;
    }

    // A continuation must reuse the session's collectible assemblies. Their
    // file paths expire at disposal and must never enter process-wide caches.
    private ImmutableDictionary<string, Assembly>? _submissionAssemblies;

    internal void RegisterSubmissionAssemblies(ImmutableDictionary<string, Assembly> assemblies) =>
        _submissionAssemblies = assemblies;

    private void RegisterSharedMetadataAssemblyPath(string name, string path)
    {
        if (_submissionAssemblies?.ContainsKey(name) != true)
            s_globalAssemblyPathMap[name] = path;
    }

    // Cache only successful name reads. Each lookup still observes the caller's
    // assembly order and load contexts without keeping collectible assemblies alive.
    private static readonly ConditionalWeakTable<Assembly, string> s_loadedNames = new();

    private static string? GetLoadedName(Assembly assembly)
    {
        if (s_loadedNames.TryGetValue(assembly, out var cached))
            return cached;

        var name = assembly.GetName().Name;
        if (name is not null)
            s_loadedNames.TryAdd(assembly, name);

        return name;
    }

    internal static Assembly? FindLoadedAssembly(Assembly[] assemblies, string name)
    {
        foreach (var assembly in assemblies)
        {
            try
            {
                if (string.Equals(GetLoadedName(assembly), name, StringComparison.OrdinalIgnoreCase) &&
                    AssemblyLoadContext.GetLoadContext(assembly) is not FrameworkLoadContext)
                    return assembly;
            }
            catch (BadImageFormatException)
            {
                // An unrelated loaded assembly can have unreadable identity metadata.
                continue;
            }
        }

        return null;
    }

    internal Assembly? ResolveEmitCoreAssembly()
    {
        var loadedSystemRuntime = FindLoadedAssembly(AppDomain.CurrentDomain.GetAssemblies(), "System.Runtime");
        if (loadedSystemRuntime is not null)
            return loadedSystemRuntime;

        if (_assemblyPathMap.TryGetValue("System.Runtime", out var systemRuntimePath))
        {
            try
            {
                var identity = DotNetMetadataContextFactory.ReadAssemblyName(systemRuntimePath);
                var loaded = LoadRuntimeAssemblyFromPath(identity, systemRuntimePath);
                if (loaded is not null)
                    return loaded;
            }
            catch
            {
            }
        }

        try
        {
            return System.Reflection.Assembly.Load("System.Runtime");
        }
        catch
        {
            return null;
        }
    }

    internal void RegisterMetadataAssemblyPath(string name, string path)
    {
        _assemblyPathMap[name] = path;
        RegisterSharedMetadataAssemblyPath(name, path);
    }

    internal string? GetRegisteredMetadataAssemblyPath(string name)
        => _assemblyPathMap.TryGetValue(name, out var path) ? path : null;

    internal Assembly? RegisterRuntimeAssembly(Assembly? metadataAssembly, string? explicitPath = null)
    {
        if (metadataAssembly is null)
            return null;

        EnsureTrustedPlatformAssembliesCached();

        var identity = metadataAssembly.GetName();
        var identityName = identity.Name;
        if (!string.IsNullOrEmpty(explicitPath) && identityName is not null)
            _assemblyPathMap[identityName] = explicitPath;
        else if (identityName is not null)
        {
            if (!_assemblyPathMap.ContainsKey(identityName) && s_globalAssemblyPathMap.TryGetValue(identityName, out var sharedPath))
                _assemblyPathMap.TryAdd(identityName, sharedPath);

            try
            {
                var metadataLocation = metadataAssembly.Location;
                if (!string.IsNullOrEmpty(metadataLocation) && !_assemblyPathMap.ContainsKey(identityName))
                {
                    _assemblyPathMap[identityName] = metadataLocation;
                }
            }
            catch (NotSupportedException)
            {
                // Dynamic assemblies can throw when querying Location.
            }
        }

        if (identityName is not null && _submissionAssemblies is { } submissions &&
            submissions.TryGetValue(identityName, out var submission))
        {
            _metadataToRuntimeAssemblyMap[metadataAssembly] = submission;
            _runtimeAssemblyCache[identityName] = submission;
            return submission;
        }

        if (_metadataToRuntimeAssemblyMap.TryGetValue(metadataAssembly, out var cached))
            return cached;

        // A shared framework can be referenced by different projects in either order.
        // Never reuse another version's implementation from a simple-name cache.
        if (identityName is not null && explicitPath is not null &&
            TryLoadSharedFramework(identity, explicitPath) is { } frameworkAssembly)
        {
            _metadataToRuntimeAssemblyMap[metadataAssembly] = frameworkAssembly;
            _runtimeAssemblyCache[identityName] = frameworkAssembly;
            return frameworkAssembly;
        }

        if (identityName is not null &&
            !_runtimeAssemblyCache.ContainsKey(identityName) &&
            s_globalRuntimeAssemblyCache.TryGetValue(identityName, out var sharedRuntimeAssembly))
        {
            _runtimeAssemblyCache.TryAdd(identityName, sharedRuntimeAssembly);
        }

        Assembly? runtimeAssembly = null;
        string? resolvedPath = null;

        if (identityName is not null)
        {
            var alreadyLoaded = FindLoadedAssembly(AppDomain.CurrentDomain.GetAssemblies(), identityName);

            if (alreadyLoaded is not null)
            {
                runtimeAssembly = alreadyLoaded;
                if (!string.IsNullOrEmpty(alreadyLoaded.Location))
                    resolvedPath = alreadyLoaded.Location;
            }
        }

        if (identityName is not null && _runtimeAssemblyCache.TryGetValue(identityName, out var fromCache))
        {
            runtimeAssembly = fromCache;
            if (!string.IsNullOrEmpty(runtimeAssembly.Location))
                resolvedPath = runtimeAssembly.Location;
        }
        else if (identityName is not null && _assemblyPathMap.TryGetValue(identityName, out var knownPath))
        {
            var runtimePath = DotNetRuntimeAssemblyPathResolver.FindImplementation(knownPath) ?? knownPath;
            runtimeAssembly = LoadRuntimeAssemblyFromPath(identity, runtimePath);
            if (runtimeAssembly is not null)
            {
                resolvedPath = !string.IsNullOrEmpty(runtimeAssembly.Location)
                    ? runtimeAssembly.Location
                    : runtimePath;
            }
            else if (!string.Equals(runtimePath, knownPath, StringComparison.OrdinalIgnoreCase) &&
                     LoadRuntimeAssemblyFromPath(identity, knownPath) is { } metadataAssemblyRuntime)
            {
                runtimeAssembly = metadataAssemblyRuntime;
                resolvedPath = !string.IsNullOrEmpty(runtimeAssembly.Location)
                    ? runtimeAssembly.Location
                    : knownPath;
            }
        }

        if (runtimeAssembly is null && !string.IsNullOrEmpty(explicitPath))
        {
            var runtimePath = DotNetRuntimeAssemblyPathResolver.FindImplementation(explicitPath) ?? explicitPath;
            runtimeAssembly = LoadRuntimeAssemblyFromPath(identity, runtimePath);
            if (runtimeAssembly is not null)
            {
                resolvedPath = !string.IsNullOrEmpty(runtimeAssembly.Location)
                    ? runtimeAssembly.Location
                    : runtimePath;
            }
            else if (!string.Equals(runtimePath, explicitPath, StringComparison.OrdinalIgnoreCase) &&
                     LoadRuntimeAssemblyFromPath(identity, explicitPath) is { } metadataAssemblyRuntime)
            {
                runtimeAssembly = metadataAssemblyRuntime;
                resolvedPath = !string.IsNullOrEmpty(runtimeAssembly.Location)
                    ? runtimeAssembly.Location
                    : explicitPath;
            }
        }

        if (runtimeAssembly is null)
        {
            runtimeAssembly = LoadRuntimeAssemblyByName(identity);
            if (runtimeAssembly is not null && !string.IsNullOrEmpty(runtimeAssembly.Location))
                resolvedPath = runtimeAssembly.Location;
        }

        if (runtimeAssembly is null)
        {
            runtimeAssembly = MapToRuntimeImplementation(identity);
            if (runtimeAssembly is not null && !string.IsNullOrEmpty(runtimeAssembly.Location))
                resolvedPath = runtimeAssembly.Location;
        }

        if (runtimeAssembly is not null)
        {
            if (identityName is not null)
            {
                _runtimeAssemblyCache[identityName] = runtimeAssembly;

                if (!string.IsNullOrEmpty(resolvedPath))
                {
                    _assemblyPathMap[identityName] = resolvedPath;
                    s_globalAssemblyPathMap[identityName] = resolvedPath;
                }
                else if (!string.IsNullOrEmpty(runtimeAssembly.Location))
                {
                    _assemblyPathMap[identityName] = runtimeAssembly.Location;
                    s_globalAssemblyPathMap[identityName] = runtimeAssembly.Location;
                }

                s_globalRuntimeAssemblyCache[identityName] = runtimeAssembly;
            }

            _metadataToRuntimeAssemblyMap[metadataAssembly] = runtimeAssembly;
        }

        return runtimeAssembly;
    }

    private void EnsureTrustedPlatformAssembliesCached()
    {
        if (_trustedPlatformAssembliesCached)
            return;

        var platformNames = s_platformNames.Value;
        foreach (var (assemblyName, path) in s_globalAssemblyPathMap)
            _assemblyPathMap.TryAdd(assemblyName, path);

        // A shared path permits dependency resolution. Only platform assemblies provide implicit types.
        foreach (var assemblyName in platformNames)
        {
            if (s_globalRuntimeAssemblyCache.TryGetValue(assemblyName, out var assembly))
                _runtimeAssemblyCache.TryAdd(assemblyName, assembly);
        }

        _trustedPlatformAssembliesCached = true;
    }

    private static ImmutableArray<string> ReadPlatformNames()
    {
        var names = ImmutableArray.CreateBuilder<string>();
        var loaded = AppDomain.CurrentDomain.GetAssemblies();
        var platformAssemblies = AppContext.GetData("TRUSTED_PLATFORM_ASSEMBLIES") as string;
        if (!string.IsNullOrWhiteSpace(platformAssemblies))
        {
            var candidates = platformAssemblies.Split(Path.PathSeparator, StringSplitOptions.RemoveEmptyEntries);

            foreach (var candidate in candidates)
            {
                if (string.IsNullOrWhiteSpace(candidate) || !File.Exists(candidate))
                    continue;

                System.Reflection.AssemblyName? candidateIdentity;
                try
                {
                    candidateIdentity = DotNetMetadataContextFactory.ReadAssemblyName(candidate);
                }
                catch
                {
                    continue;
                }

                if (candidateIdentity.Name is not { Length: > 0 } candidateName)
                    continue;

                names.Add(candidateName);
                s_globalAssemblyPathMap.TryAdd(candidateName, candidate);

                if (s_globalRuntimeAssemblyCache.ContainsKey(candidateName))
                    continue;

                var alreadyLoaded = FindLoadedAssembly(loaded, candidateName);

                if (alreadyLoaded is not null)
                    s_globalRuntimeAssemblyCache.TryAdd(candidateName, alreadyLoaded);
            }
        }
        return names.ToImmutable();
    }

    private Assembly? MapToRuntimeImplementation(AssemblyName identity)
    {
        if (identity.Name is null)
            return null;

        var runtimeCoreIdentity = RuntimeCoreAssembly.GetName();

        if (string.Equals(identity.Name, runtimeCoreIdentity.Name, StringComparison.OrdinalIgnoreCase))
            return RuntimeCoreAssembly;

        if (string.Equals(identity.Name, "System.Runtime", StringComparison.OrdinalIgnoreCase))
            return RuntimeCoreAssembly;

        if (string.Equals(identity.Name, "System.Private.CoreLib", StringComparison.OrdinalIgnoreCase))
            return RuntimeCoreAssembly;

        return null;
    }

    private static readonly ConcurrentDictionary<string, Lazy<FrameworkLoadContext>> s_frameworks = new();

    // In-memory macros have no dependency directory. Share only an exact
    // identity already loaded in one of our isolated framework contexts.
    internal static Assembly? FindLoadedFrameworkAssembly(AssemblyName identity)
    {
        if (identity.Version is null)
            return null;

        var fullName = identity.FullName;
        foreach (var (_, framework) in s_frameworks)
        {
            if (!framework.IsValueCreated)
                continue;

            foreach (var assembly in framework.Value.Assemblies)
            {
                if (string.Equals(assembly.FullName, fullName, StringComparison.OrdinalIgnoreCase))
                    return assembly;
            }
        }

        return null;
    }

    private static Assembly? TryLoadSharedFramework(AssemblyName identity, string reference)
    {
        if (!reference.Contains("Microsoft.AspNetCore.App.Ref", StringComparison.OrdinalIgnoreCase) ||
            (identity.Version?.Major == Environment.Version.Major && s_platformNames.Value.Contains("Microsoft.AspNetCore")) ||
            DotNetRuntimeAssemblyPathResolver.FindImplementation(reference) is not { } path ||
            Path.GetDirectoryName(path) is not { } directory ||
            Path.GetFileName(Path.GetDirectoryName(directory)) != "Microsoft.AspNetCore.App")
            return null;

        var context = s_frameworks.GetOrAdd(directory, static root =>
            new Lazy<FrameworkLoadContext>(() => new FrameworkLoadContext(root))).Value;
        return LoadRuntimeAssemblyFromPath(identity, path, context);
    }

    private sealed class FrameworkLoadContext(string directory) : AssemblyLoadContext(directory)
    {
        protected override Assembly? Load(AssemblyName identity)
        {
            if (identity.Name is not { Length: > 0 } name || Path.GetFileName(name) != name)
                return null;

            var path = Path.Combine(directory, name + ".dll");
            return File.Exists(path) ? LoadFromAssemblyPath(path) : null;
        }
    }

    private static Assembly? LoadRuntimeAssemblyFromPath(AssemblyName identity, string? path, AssemblyLoadContext? context = null)
    {
        if (string.IsNullOrEmpty(path))
            return null;

        try
        {
            return (context ?? AssemblyLoadContext.Default).LoadFromAssemblyPath(path);
        }
        catch (FileLoadException)
        {
            return LoadRuntimeAssemblyByName(identity);
        }
        catch (BadImageFormatException)
        {
            return null;
        }
        catch (FileNotFoundException)
        {
            return LoadRuntimeAssemblyByName(identity);
        }
    }

    private static Assembly? LoadRuntimeAssemblyByName(AssemblyName identity)
    {
        try
        {
            return System.Reflection.Assembly.Load(identity);
        }
        catch
        {
            return null;
        }
    }

    internal Type? ResolveRuntimeType(PENamedTypeSymbol symbol)
    {
        if (symbol is null)
            throw new ArgumentNullException(nameof(symbol));

        var metadataName = ((NamedTypeSymbol)symbol).ToFullyQualifiedMetadataName();

        if (string.IsNullOrEmpty(metadataName))
            return null;

        if (symbol.ContainingAssembly is PEAssemblySymbol peAssembly &&
            RegisterRuntimeAssembly(peAssembly.GetAssemblyInfo()) is { } containingRuntimeAssembly &&
            GetTypeSafe(containingRuntimeAssembly, metadataName) is { } containingRuntimeType)
        {
            return containingRuntimeType;
        }

        var resolved = ResolveRuntimeType(metadataName);
        if (resolved is not null)
            return resolved;

        if (symbol.ContainingAssembly is PEAssemblySymbol peAssembly2)
        {
            if (!string.IsNullOrEmpty(peAssembly2.FullName))
            {
                var qualifiedName = $"{metadataName}, {peAssembly2.FullName}";
                var qualifiedType = GetTypeSafe(qualifiedName);
                if (qualifiedType is not null)
                {
                    RegisterRuntimeAssembly(qualifiedType.Assembly);
                    return qualifiedType;
                }
            }

            if (!string.IsNullOrEmpty(peAssembly2.Name))
            {
                try
                {
                    var assembly = System.Reflection.Assembly.Load(new AssemblyName(peAssembly2.Name));
                    RegisterRuntimeAssembly(assembly);
                    var type = GetTypeSafe(assembly, metadataName);
                    if (type is not null)
                        return type;
                }
                catch
                {
                    // Ignore load failures and fall through to null.
                }
            }
        }

        return null;
    }

    internal Type? ResolveRuntimeType(System.Reflection.TypeInfo metadataType)
    {
        if (metadataType is null)
            throw new ArgumentNullException(nameof(metadataType));

        RegisterRuntimeAssembly(metadataType.Assembly);

        if (metadataType.FullName is { Length: > 0 } fullName)
        {
            var resolved = ResolveRuntimeType(fullName);
            if (resolved is not null)
                return resolved;
        }

        if (metadataType.AssemblyQualifiedName is { Length: > 0 } qualifiedName)
            return GetTypeSafe(qualifiedName);

        return null;
    }

    internal Type? ResolveRuntimeType(string metadataName)
    {
        if (metadataName is null)
            throw new ArgumentNullException(nameof(metadataName));

        if (GetTypeSafe(RuntimeCoreAssembly, metadataName) is { } coreType)
            return coreType;

        foreach (var (key, runtimeAssembly) in _runtimeAssemblyCache)
        {
            var candidate = GetTypeSafe(runtimeAssembly, metadataName);
            if (candidate is not null)
                return candidate;
        }

        return GetTypeSafe(metadataName);
    }

    private static Type? GetTypeSafe(Assembly assembly, string metadataName)
    {
        try
        {
            return assembly.GetType(metadataName, throwOnError: false, ignoreCase: false);
        }
        catch (BadImageFormatException)
        {
            return null;
        }
        catch (FileLoadException)
        {
            return null;
        }
        catch (FileNotFoundException)
        {
            return null;
        }
        catch (NotSupportedException)
        {
            return null;
        }
        catch (ReflectionTypeLoadException)
        {
            return null;
        }
        catch (TypeLoadException)
        {
            return null;
        }
    }

    private static Type? GetTypeSafe(string assemblyQualifiedOrMetadataName)
    {
        try
        {
            return Type.GetType(assemblyQualifiedOrMetadataName, throwOnError: false);
        }
        catch (BadImageFormatException)
        {
            return null;
        }
        catch (FileLoadException)
        {
            return null;
        }
        catch (FileNotFoundException)
        {
            return null;
        }
        catch (NotSupportedException)
        {
            return null;
        }
        catch (ReflectionTypeLoadException)
        {
            return null;
        }
        catch (TypeLoadException)
        {
            return null;
        }
    }
}
