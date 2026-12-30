using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface CollectionBuilderLookup
{
    NamedTypeSymbol? LookupBuilder(string metadataName);
}

internal readonly record struct CollectionFactory(NamedTypeSymbol Builder, string Method);

internal static class CollectionBuilderDiscovery
{
    internal const string AttributeName = "System.Runtime.CompilerServices.CollectionBuilderAttribute";

    internal static CollectionFactory? Find(CollectionBuilderLookup lookup, NamedTypeSymbol target)
    {
        var definition = target.OriginalDefinition as NamedTypeSymbol ?? target;
        foreach (var attribute in definition.GetAttributes())
        {
            if (attribute.AttributeClass?.ToFullyQualifiedMetadataName() != AttributeName)
                continue;

            var arguments = attribute.ConstructorArguments;
            if (arguments.Length == 2 && arguments[0].Kind == TypedConstantKind.Type &&
                arguments[0].Value is NamedTypeSymbol builder && arguments[1].Value is string method)
                return new CollectionFactory(builder, method);
        }

        return PeCollectionBuilderDiscovery.Find(lookup, definition);
    }

    internal static CollectionFactory? ByConvention(CollectionBuilderLookup lookup, NamedTypeSymbol target, string metadataName)
    {
        if (CollectionBuilderBinding.ElementType(target) is null)
            return null;

        var ns = target.ContainingNamespace?.ToDisplayString();
        if (string.IsNullOrEmpty(ns) || lookup.LookupBuilder($"{ns}.{target.Name}") is not { } builder)
            return null;

        foreach (var member in builder.GetMembers("Create"))
        {
            if (member is not MethodSymbol { IsStatic: true, ReturnType: NamedTypeSymbol result })
                continue;
            if ((result.OriginalDefinition ?? result).ToFullyQualifiedMetadataName() == metadataName)
                return new CollectionFactory(builder, "Create");
        }

        return null;
    }
}

// Both targets can consume PE references from the host.
internal static class PeCollectionBuilderDiscovery
{
    internal static CollectionFactory? Find(CollectionBuilderLookup lookup, NamedTypeSymbol definition)
    {
        if (MetadataType(definition) is not { } pe)
            return null;

        var factory = Decode(lookup, PENamedTypeSymbol.GetCustomAttributesSafe(pe.GetTypeInfo()));
        if (factory is not null)
            return factory;

        var name = definition.ToFullyQualifiedMetadataName();
        foreach (var assembly in AppDomain.CurrentDomain.GetAssemblies())
        {
            Type? candidate;
            try
            {
                candidate = assembly.GetType(name, false, false);
            }
            catch
            {
                // A failed assembly probe does not rule out a later match.
                continue;
            }

            if (candidate is null)
                continue;
            factory = Decode(lookup, candidate.GetCustomAttributesData());
            break;
        }

        return factory ?? CollectionBuilderDiscovery.ByConvention(lookup, definition, name);
    }

    internal static CollectionFactory? Decode(CollectionBuilderLookup lookup, IEnumerable<CustomAttributeData> attributes)
    {
        foreach (var attribute in attributes)
        {
            if (attribute.AttributeType.FullName != CollectionBuilderDiscovery.AttributeName)
                continue;

            try
            {
                var arguments = attribute.ConstructorArguments;
                if (arguments.Count == 2 && arguments[0].Value is Type type && arguments[1].Value is string method &&
                    lookup.LookupBuilder(MetadataName(type)) is { } builder)
                    return new CollectionFactory(builder, method);
            }
            catch (ArgumentException)
            {
                // Some metadata contexts cannot resolve the builder type.
                continue;
            }
        }

        return null;
    }

    private static string MetadataName(Type type)
        => type.DeclaringType is { } parent ? $"{MetadataName(parent)}+{type.Name}" : type.FullName ?? type.Name;

    private static PENamedTypeSymbol? MetadataType(NamedTypeSymbol type)
    {
        if (type is PENamedTypeSymbol direct)
            return direct;

        var seen = new HashSet<NamedTypeSymbol>(ReferenceEqualityComparer.Instance);
        var queue = new Queue<NamedTypeSymbol>();
        queue.Enqueue(type);
        while (queue.Count > 0)
        {
            var current = queue.Dequeue();
            if (!seen.Add(current))
                continue;
            if (current is PENamedTypeSymbol pe)
                return pe;
            if (current.OriginalDefinition is NamedTypeSymbol original && !ReferenceEquals(current, original))
                queue.Enqueue(original);
            if (current.ConstructedFrom is NamedTypeSymbol source && !ReferenceEquals(current, source))
                queue.Enqueue(source);
        }

        return null;
    }
}
