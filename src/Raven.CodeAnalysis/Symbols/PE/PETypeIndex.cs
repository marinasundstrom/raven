using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Symbols;

internal sealed class PETypeIndex
{
    private readonly ImmutableDictionary<string, ImmutableArray<Type>> _topLevelTypesByNamespace;
    private readonly ImmutableDictionary<(string NamespaceName, string Name), ImmutableArray<Type>> _topLevelTypesByNamespaceAndName;
    private readonly ImmutableDictionary<(string Name, int Arity), ImmutableArray<Type>> _typesBySimpleName;
    private readonly ImmutableHashSet<string> _namespaces;

    private PETypeIndex(
        ImmutableDictionary<string, ImmutableArray<Type>> topLevelTypesByNamespace,
        ImmutableDictionary<(string NamespaceName, string Name), ImmutableArray<Type>> topLevelTypesByNamespaceAndName,
        ImmutableDictionary<(string Name, int Arity), ImmutableArray<Type>> typesBySimpleName,
        ImmutableHashSet<string> namespaces)
    {
        _topLevelTypesByNamespace = topLevelTypesByNamespace;
        _topLevelTypesByNamespaceAndName = topLevelTypesByNamespaceAndName;
        _typesBySimpleName = typesBySimpleName;
        _namespaces = namespaces;
    }

    public static PETypeIndex Create(ImmutableArray<Type> types)
    {
        var typesByNamespace = new Dictionary<string, ImmutableArray<Type>.Builder>(StringComparer.Ordinal);
        var typesByNamespaceAndName = new Dictionary<(string NamespaceName, string Name), ImmutableArray<Type>.Builder>();
        var typesBySimpleName = new Dictionary<(string Name, int Arity), ImmutableArray<Type>.Builder>();
        var namespaces = ImmutableHashSet.CreateBuilder<string>(StringComparer.Ordinal);
        namespaces.Add(string.Empty);

        foreach (var type in types)
        {
            var namespaceName = type.Namespace ?? string.Empty;
            AddNamespaceAndParents(namespaces, namespaceName);
            var simpleName = StripArity(type.Name);
            Add(typesBySimpleName, (simpleName, GetArity(type.Name)), type);

            if (type.IsNested)
                continue;

            Add(typesByNamespace, namespaceName, type);
            Add(typesByNamespaceAndName, (namespaceName, simpleName), type);

            if (!string.Equals(type.Name, simpleName, StringComparison.Ordinal))
                Add(typesByNamespaceAndName, (namespaceName, type.Name), type);
        }

        return new PETypeIndex(
            Freeze(typesByNamespace),
            Freeze(typesByNamespaceAndName),
            Freeze(typesBySimpleName),
            namespaces.ToImmutable());
    }

    public ImmutableArray<Type> GetTopLevelTypes(string namespaceMetadataName)
        => _topLevelTypesByNamespace.TryGetValue(namespaceMetadataName, out var types)
            ? types
            : ImmutableArray<Type>.Empty;

    public ImmutableArray<Type> GetTopLevelTypes(string namespaceMetadataName, string name)
        => _topLevelTypesByNamespaceAndName.TryGetValue((namespaceMetadataName, name), out var types)
            ? types
            : ImmutableArray<Type>.Empty;

    public ImmutableArray<Type> GetTypesBySimpleName(string name, int arity)
        => _typesBySimpleName.TryGetValue((name, arity), out var types)
            ? types
            : ImmutableArray<Type>.Empty;

    public bool NamespaceExists(string metadataName)
        => _namespaces.Contains(metadataName);

    public ImmutableArray<string> GetDirectNestedNamespaceNames(string namespaceMetadataName)
    {
        var prefix = string.IsNullOrEmpty(namespaceMetadataName)
            ? string.Empty
            : namespaceMetadataName + ".";
        var builder = ImmutableArray.CreateBuilder<string>();
        var seen = new HashSet<string>(StringComparer.Ordinal);

        foreach (var candidate in _namespaces)
        {
            if (!candidate.StartsWith(prefix, StringComparison.Ordinal) ||
                candidate.Length <= prefix.Length)
            {
                continue;
            }

            var remainder = candidate[prefix.Length..];
            var separator = remainder.IndexOf('.');
            var name = separator >= 0 ? remainder[..separator] : remainder;

            if (seen.Add(name))
                builder.Add(name);
        }

        return builder.ToImmutable();
    }

    private static void AddNamespaceAndParents(ImmutableHashSet<string>.Builder namespaces, string namespaceName)
    {
        var current = namespaceName;
        namespaces.Add(current);

        var separator = current.LastIndexOf('.');
        while (separator >= 0)
        {
            current = current[..separator];
            namespaces.Add(current);
            separator = current.LastIndexOf('.');
        }
    }

    private static void Add(Dictionary<string, ImmutableArray<Type>.Builder> map, string key, Type type)
    {
        if (!map.TryGetValue(key, out var builder))
        {
            builder = ImmutableArray.CreateBuilder<Type>();
            map.Add(key, builder);
        }

        builder.Add(type);
    }

    private static void Add<TKey>(Dictionary<TKey, ImmutableArray<Type>.Builder> map, TKey key, Type type)
        where TKey : notnull
    {
        if (!map.TryGetValue(key, out var builder))
        {
            builder = ImmutableArray.CreateBuilder<Type>();
            map.Add(key, builder);
        }

        builder.Add(type);
    }

    private static ImmutableDictionary<string, ImmutableArray<Type>> Freeze(Dictionary<string, ImmutableArray<Type>.Builder> map)
    {
        var builder = ImmutableDictionary.CreateBuilder<string, ImmutableArray<Type>>(StringComparer.Ordinal);
        foreach (var (key, value) in map)
            builder.Add(key, value.ToImmutable());

        return builder.ToImmutable();
    }

    private static ImmutableDictionary<TKey, ImmutableArray<Type>> Freeze<TKey>(Dictionary<TKey, ImmutableArray<Type>.Builder> map)
        where TKey : notnull
    {
        var builder = ImmutableDictionary.CreateBuilder<TKey, ImmutableArray<Type>>();
        foreach (var (key, value) in map)
            builder.Add(key, value.ToImmutable());

        return builder.ToImmutable();
    }

    private static string StripArity(string name)
    {
        var index = name.IndexOf('`');
        return index >= 0 ? name[..index] : name;
    }

    private static int GetArity(string name)
    {
        var index = name.IndexOf('`');
        return index >= 0 && int.TryParse(name.AsSpan(index + 1), out var arity)
            ? arity
            : 0;
    }

}
