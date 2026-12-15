namespace Raven.CodeAnalysis;

internal interface CollectionElementServices
{
    TypeSymbol ObjectType { get; }
    TypeSymbol? CommonType(TypeSymbol left, TypeSymbol right);
    bool IsEnumerableFallback(NamedTypeSymbol type);
}

internal readonly record struct SpreadSource(bool IsEnumerable, TypeSymbol Element);
internal readonly record struct CollectionElementResult(TypeSymbol Element, TypeSymbol? Conflict);

internal static class CollectionElementInference
{
    internal static CollectionElementResult Infer(CollectionElementServices services, IReadOnlyList<BoundExpression> elements)
    {
        TypeSymbol? inferred = null;
        for (var i = 0; i < elements.Count; i++)
        {
            var element = elements[i];
            if (element.Type is not { } type)
                continue;

            var candidate = TypeSymbolNormalization.NormalizeForInference(
                element is BoundSpreadElement ? Spread(services, type).Element : type);
            if (candidate.TypeKind == TypeKind.Error)
                continue;

            if (inferred is null)
            {
                inferred = candidate;
                continue;
            }

            if (services.CommonType(inferred, candidate) is not { } merged)
                return new(inferred, candidate);

            inferred = merged;
        }
        return new(inferred ?? services.ObjectType, null);
    }

    internal static SpreadSource Spread(CollectionElementServices services, TypeSymbol type)
    {
        if (type is ArrayTypeSymbol array)
            return new(true, array.ElementType);

        if (type is not NamedTypeSymbol named)
            return new(false, services.ObjectType);

        if (EnumerableElement(named) is { } item)
            return new(true, item);

        var valid = services.IsEnumerableFallback(named);
        return new(valid, named.TypeArguments.Length == 1 ? named.TypeArguments[0] : services.ObjectType);
    }

    internal static TypeSymbol? EnumerableElement(NamedTypeSymbol type)
    {
        if (DirectElement(type) is { } direct)
            return direct;

        foreach (var contract in type.AllInterfaces)
        {
            if (DirectElement(contract) is { } inherited)
                return inherited;
        }
        return null;
    }

    private static TypeSymbol? DirectElement(NamedTypeSymbol type)
    {
        if (type.SpecialType != SpecialType.System_Collections_Generic_IEnumerable_T &&
            !IsEnumerableDefinition(type.OriginalDefinition ?? type))
            return null;

        var arguments = type.TypeArguments;
        return arguments.Length == 1 ? arguments[0] : null;
    }

    private static bool IsEnumerableDefinition(TypeSymbol definition)
        => definition.MetadataName == "IEnumerable`1" && definition.ContainingNamespace is
        {
            Name: "Generic",
            ContainingNamespace:
            {
                Name: "Collections",
                ContainingNamespace:
                {
                    Name: "System",
                    ContainingNamespace.IsGlobalNamespace: true
                }
            }
        };
}
