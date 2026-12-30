namespace Raven.CodeAnalysis;

internal interface CollectionElementServices
{
    TypeSymbol ObjectType { get; }
    TypeSymbol? CommonType(TypeSymbol left, TypeSymbol right);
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

        var shape = Classify(type);
        return new(shape.IsEnumerable, shape.Element ?? services.ObjectType);
    }

    internal static TypeSymbol? EnumerableElement(NamedTypeSymbol type) => Classify(type).Element;

    private readonly record struct EnumerableShape(bool IsEnumerable, TypeSymbol? Element);

    private static EnumerableShape Classify(TypeSymbol type)
    {
        if (type is not (NamedTypeSymbol or TypeParameterSymbol))
            return default;

        var result = type is NamedTypeSymbol named ? Direct(named) : default;
        if (result.Element is not null)
            return result;

        // A non-generic interface can precede IEnumerable<T> in the same closure.
        foreach (var contract in type.AllInterfaces)
        {
            var inherited = Direct(contract);
            if (inherited.Element is not null)
                return inherited;
            if (inherited.IsEnumerable)
                result = inherited;
        }
        return result;
    }

    private static EnumerableShape Direct(NamedTypeSymbol type)
    {
        var kind = type.SpecialType;
        if (kind is not (SpecialType.System_Collections_IEnumerable or SpecialType.System_Collections_Generic_IEnumerable_T))
        {
            var definition = type.OriginalDefinition ?? type;
            if (definition.MetadataName == "IEnumerable" && IsCollections(definition.ContainingNamespace))
                return new(true, null);
            if (definition.MetadataName != "IEnumerable`1" ||
                definition.ContainingNamespace is not { Name: "Generic" } ns || !IsCollections(ns.ContainingNamespace))
                return default;
        }
        else if (kind == SpecialType.System_Collections_IEnumerable)
        {
            return new(true, null);
        }

        var arguments = type.TypeArguments;
        return new(true, arguments.Length == 1 ? arguments[0] : null);
    }

    private static bool IsCollections(NamespaceSymbol? ns) => ns is
    {
        Name: "Collections",
        ContainingNamespace: { Name: "System", ContainingNamespace.IsGlobalNamespace: true }
    };
}
