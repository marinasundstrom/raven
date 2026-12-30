using System.Collections.Concurrent;
using System.Reflection;

namespace Raven.CodeAnalysis;

/// <summary>Shares a single lazy assembly scan across extension roles for this reference.</summary>
internal sealed class ExtensionCatalog
{
    private readonly Lazy<Type[]> _types;
    private readonly ConcurrentDictionary<Type, Type[]> _byContract = new();

    internal ExtensionCatalog(Assembly assembly)
    {
        ArgumentNullException.ThrowIfNull(assembly);
        _types = new Lazy<Type[]>(() => GetLoadableTypes(assembly));
    }

    internal static Func<IEnumerable<T>> FromType<T>(Type type, string parameterName)
    {
        ArgumentNullException.ThrowIfNull(type, parameterName);
        if (!CanCreate(type, typeof(T)))
            throw new ArgumentException($"Type must be a concrete {typeof(T).Name} with a public parameterless constructor.", parameterName);

        return () => [(T)Activator.CreateInstance(type)!];
    }

    internal IEnumerable<T> Create<T>()
    {
        var types = _byContract.GetOrAdd(typeof(T), static (contract, catalog) => catalog.Discover(contract), this);
        return types.Select(static type => (T)Activator.CreateInstance(type)!);
    }

    private Type[] Discover(Type contract) =>
        _types.Value.Where(type => CanCreate(type, contract))
            .OrderBy(static type => type.FullName, StringComparer.Ordinal)
            .ToArray();

    private static bool CanCreate(Type type, Type contract) =>
        contract.IsAssignableFrom(type) && !type.IsAbstract && !type.ContainsGenericParameters &&
        !type.IsByRefLike && (type.IsValueType || type.GetConstructor(Type.EmptyTypes) is not null);

    private static Type[] GetLoadableTypes(Assembly assembly)
    {
        try
        {
            return assembly.GetTypes();
        }
        catch (ReflectionTypeLoadException exception)
        {
            return exception.Types.OfType<Type>().ToArray();
        }
    }
}
