using System;
using System.Collections.Concurrent;
using System.IO;
using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Metadata;

// Per-compilation symbol ownership; only the underlying metadata session may
// be reused by another snapshot. Reflection and PE symbol construction stay here.
internal sealed partial class DotNetSemanticDataLoader(DotNetMetadataSession session, ReflectionTypeLoader typeLoader, DotNetMetadataHost hostRuntime) : ISemanticDataLoader
{
    private readonly DotNetMetadataSession _session = session;
    private readonly ConcurrentDictionary<Assembly, AssemblySymbol> _assemblySymbols = new();
    private readonly ConcurrentDictionary<string, Assembly> _lazyMetadataAssemblies = new();

    public AssemblySymbol? LoadReference(MetadataReference reference)
    {
        if (reference is not PortableExecutableReference portable)
            throw new InvalidOperationException();

        var fullPath = Path.GetFullPath(portable.FilePath);
        Assembly? assembly = null;
        try
        {
            assembly = LoadMetadataAssembly(fullPath);
        }
        catch (IOException error) when (portable.IsRuntimeDiscovery &&
            error is FileNotFoundException or DirectoryNotFoundException && !File.Exists(fullPath))
        {
            // A temporary host assembly may disappear after runtime discovery.
            return null;
        }
        catch (BadImageFormatException)
        {
            // Mixed MSBuild inputs may include native PE files. Preserve their
            // existing omission while continuing to load managed references.
            return null;
        }

        hostRuntime.RegisterRuntimeAssembly(assembly, fullPath);
        return GetAssembly(assembly, fullPath);
    }

    private Assembly LoadMetadataAssembly(string fullPath)
    {
        if (_lazyMetadataAssemblies.TryGetValue(fullPath, out var cachedByPath))
            return cachedByPath;

        System.Reflection.AssemblyName? identity = null;
        var simpleName = _session.GetLoadedSimpleName(fullPath);
        try
        {
            if (simpleName is null)
            {
                identity = DotNetMetadataContextFactory.ReadAssemblyName(fullPath);
                simpleName = identity.Name;
            }

            if (simpleName is not null)
                hostRuntime.RegisterMetadataAssemblyPath(simpleName, fullPath);
        }
        catch
        {
            // Fall through and attempt to load by path directly.
        }

        var assembly = _session.LoadFromPath(fullPath, identity, simpleName);

        _lazyMetadataAssemblies[fullPath] = assembly;

        return assembly;
    }

    private AssemblySymbol GetAssembly(Assembly assembly, string? assemblyPathOverride = null)
    {
        if (_assemblySymbols.TryGetValue(assembly, out var cachedAssembly))
        {
            if (cachedAssembly is PEAssemblySymbol peAssembly)
                peAssembly.SetAssemblyPath(assemblyPathOverride);

            return cachedAssembly;
        }

        string? assemblyPath = assemblyPathOverride;
        if (assemblyPath is null)
        {
            hostRuntime.RegisterRuntimeAssembly(assembly);
            if (assembly.GetName().Name is string name)
                assemblyPath = hostRuntime.GetRegisteredMetadataAssemblyPath(name);
        }

        var assemblySymbol = new PEAssemblySymbol(assembly, [], assemblyPath);
        // Publish before following references so cycles can resolve to this symbol.
        _assemblySymbols[assembly] = assemblySymbol;
        assemblySymbol.AddModules(new PEModuleSymbol(typeLoader, assemblySymbol, assembly.ManifestModule, [],
            BindReferences(assembly)));
        return assemblySymbol;
    }

    private ImmutableArray<AssemblySymbol> BindReferences(Assembly assembly)
    {
        if (_session.TryGetResolvedReferences(assembly, out var resolved))
        {
            var symbols = ImmutableArray.CreateBuilder<AssemblySymbol>(resolved.Length);
            foreach (var reference in resolved)
            {
                try
                {
                    symbols.Add(GetAssembly(reference));
                }
                catch
                {
                    // A symbol import can still fail in this compilation.
                }
            }
            return symbols.DrainToImmutable();
        }

        // Preserve depth-first load order and leave incomplete resolutions retryable.
        var names = assembly.GetReferencedAssemblies();
        var images = ImmutableArray.CreateBuilder<Assembly>(names.Length);
        var result = ImmutableArray.CreateBuilder<AssemblySymbol>(names.Length);
        foreach (var name in names)
        {
            try
            {
                var image = _session.LoadFromAssemblyName(name);
                images.Add(image);
                result.Add(GetAssembly(image));
            }
            catch
            {
                // Keep the remaining usable references.
            }
        }
        if (images.Count == names.Length)
            _session.RememberResolvedReferences(assembly, images.MoveToImmutable());

        return result.DrainToImmutable();
    }
}
