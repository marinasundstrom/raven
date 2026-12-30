namespace Raven.CodeAnalysis;

internal interface IndexerAccessibility
{
    bool Accessible(Symbol symbol);
}

internal static class IndexerCandidateLookup
{
    internal static List<PropertySymbol> Instance(IndexerAccessibility services, TypeSymbol type, bool setter, bool getter)
    {
        var visible = new List<PropertySymbol>();
        if (type is TypeParameterSymbol parameter)
        {
            foreach (var constraint in parameter.ConstraintTypes)
                if (constraint.TypeKind == TypeKind.Class)
                    Collect(visible, constraint);
            Inherited(visible, type);
        }
        else
        {
            Collect(visible, type);
            if (type.TypeKind == TypeKind.Interface)
                Inherited(visible, type);
        }

        // Hide inherited signatures before checking access. A read-only redeclaration
        // must never expose the setter that it hides.
        var retained = 0;
        List<PropertySymbol>? fallback = null;
        for (var i = 0; i < visible.Count; i++)
        {
            var property = visible[i];
            if (!services.Accessible(property))
                continue;
            var writable = setter && Writable(services, property);
            if ((!writable || getter) && !Readable(services, property))
                continue;
            if (setter && !writable)
            {
                // A readable instance member can still block an extension setter.
                (fallback ??= []).Add(property);
            }
            else
            {
                if (retained != i)
                    visible[retained] = property;
                retained++;
            }
        }
        if (retained < visible.Count)
            visible.RemoveRange(retained, visible.Count - retained);
        if (fallback is not null)
            visible.AddRange(fallback);
        return visible;
    }

    internal static bool Extension(IndexerAccessibility services, PropertySymbol property, bool setter, bool getter) =>
        property.IsIndexer && (!setter || Writable(services, property)) &&
        (setter && !getter || Readable(services, property));

    private static bool Readable(IndexerAccessibility services, PropertySymbol property) =>
        property.GetMethod is { } accessor && services.Accessible(accessor);

    internal static bool Writable(IndexerAccessibility services, PropertySymbol property) =>
        property.SetMethod is { MethodKind: MethodKind.PropertySet } accessor && services.Accessible(accessor);

    private static void Inherited(List<PropertySymbol> visible, TypeSymbol type)
    {
        var interfaces = type.AllInterfaces;
        if (interfaces.Length == 1)
            Collect(visible, interfaces[0]);
        else if (interfaces.Length > 1)
            foreach (var contract in interfaces.OrderByDescending(static item => item.AllInterfaces.Length))
                Collect(visible, contract);
    }

    private static void Collect(List<PropertySymbol> visible, TypeSymbol type)
    {
        foreach (var member in type.GetMembers())
            if (member is PropertySymbol { IsIndexer: true } property && !Hidden(visible, property))
                visible.Add(property);
    }

    private static bool Hidden(List<PropertySymbol> visible, PropertySymbol property)
    {
        foreach (var previous in visible)
        {
            if (previous.Name != property.Name || !SameParameters(previous, property))
                continue;
            var owner = previous.ContainingType;
            var inherited = property.ContainingType;
            var comparer = SymbolEqualityComparer.Default;
            if (comparer.Equals(owner, inherited))
                return true;
            if (owner is not null)
                foreach (var parent in owner.AllInterfaces)
                    if (comparer.Equals(parent, inherited))
                        return true;
        }
        return false;
    }

    private static bool SameParameters(PropertySymbol left, PropertySymbol right)
    {
        var first = left.Parameters;
        var second = right.Parameters;
        if (first.Length != second.Length)
            return false;
        for (var i = 0; i < first.Length; i++)
            if (!SymbolEqualityComparer.Default.Equals(first[i].Type, second[i].Type))
                return false;
        return true;
    }
}
