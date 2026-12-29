using System.Reflection;

namespace Raven.CodeAnalysis;

/// <summary>Represents a reference to one or more source generators.</summary>
public sealed class GeneratorReference
{
    private readonly Func<IEnumerable<ISourceGenerator>> _factory;

    /// <summary>Reuse the supplied generator instance.</summary>
    public GeneratorReference(ISourceGenerator generator)
    {
        ArgumentNullException.ThrowIfNull(generator);
        _factory = () => [generator];
    }

    /// <summary>Create a new generator from a concrete type on each request.</summary>
    public GeneratorReference(Type generatorType)
    {
        _factory = ExtensionCatalog.FromType<ISourceGenerator>(generatorType, nameof(generatorType));
    }

    /// <summary>Discover generator types lazily from the assembly.</summary>
    public GeneratorReference(Assembly assembly)
    {
        _factory = new ExtensionCatalog(assembly).Create<ISourceGenerator>;
    }

    internal IEnumerable<ISourceGenerator> GetGenerators() => _factory();
}
