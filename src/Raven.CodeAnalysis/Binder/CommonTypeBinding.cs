using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface CommonTypeServices
{
    TypeSymbol NumericType(SpecialType kind);
    bool CanAssign(TypeSymbol target, TypeSymbol source);
}

internal static class CommonTypeBinding
{
    private static readonly SpecialType[] NumericOrder =
    [
        SpecialType.System_Byte, SpecialType.System_SByte, SpecialType.System_Int16,
        SpecialType.System_UInt16, SpecialType.System_Int32, SpecialType.System_UInt32,
        SpecialType.System_Int64, SpecialType.System_UInt64, SpecialType.System_Single,
        SpecialType.System_Double, SpecialType.System_Decimal
    ];

    internal static bool IsNumeric(SpecialType kind) => kind is
        SpecialType.System_Byte or SpecialType.System_SByte or SpecialType.System_Int16 or
        SpecialType.System_UInt16 or SpecialType.System_Int32 or SpecialType.System_UInt32 or
        SpecialType.System_Int64 or SpecialType.System_UInt64 or SpecialType.System_Single or
        SpecialType.System_Double or SpecialType.System_Decimal;

    internal static TypeSymbol? Infer(CommonTypeServices services, TypeSymbol left, TypeSymbol right)
    {
        if (left.TypeKind == TypeKind.Error || right.TypeKind == TypeKind.Error)
            return null;
        if (SymbolEqualityComparer.Default.Equals(left, right))
            return left;

        if (IsNumeric(left.SpecialType) && IsNumeric(right.SpecialType))
        {
            foreach (var kind in NumericOrder)
            {
                var candidate = services.NumericType(kind);
                if (candidate.TypeKind != TypeKind.Error && services.CanAssign(candidate, left) && services.CanAssign(candidate, right))
                    return candidate;
            }
        }

        if (services.CanAssign(left, right))
            return left;
        if (services.CanAssign(right, left))
            return right;

        if (Carrier(left) is { } first && Carrier(right) is { } second &&
            UnionCarrierInference.Merge(first, second) is { } carrier)
            return carrier;

        if (left is not NamedTypeSymbol a || right is not NamedTypeSymbol b)
            return null;

        return ImplicitTarget(services, a, b) ?? CommonBase(services, a, b);
    }

    private static NamedTypeSymbol? Carrier(TypeSymbol type)
    {
        if (type.TryGetUnion() is { } union)
            return union;
        if (type.TryGetUnionCase() is not { } variant)
            return null;
        return type is NamedTypeSymbol named ? UnionCarrierInference.Project(named, variant) ?? variant.Union : variant.Union;
    }

    private static TypeSymbol? ImplicitTarget(CommonTypeServices services, NamedTypeSymbol left, NamedTypeSymbol right)
    {
        if (Targets(left) is not { } candidates || Targets(right) is not { } other)
            return null;

        TypeSymbol? best = null;
        foreach (var candidate in candidates)
        {
            if (!Contains(other, candidate) || !services.CanAssign(candidate, left) || !services.CanAssign(candidate, right))
                continue;
            if (best is null || (services.CanAssign(best, candidate) && !services.CanAssign(candidate, best)))
                best = candidate;
        }
        return best;
    }

    private static List<TypeSymbol>? Targets(NamedTypeSymbol source)
    {
        List<TypeSymbol>? targets = null;
        foreach (var member in source.GetMembers())
        {
            if (member is not MethodSymbol { IsStatic: true, MethodKind: MethodKind.Conversion, Name: "op_Implicit", Parameters.Length: 1 } method)
                continue;

            var target = method.ReturnType;
            if (target.SpecialType is SpecialType.System_Object or SpecialType.System_ValueType ||
                target.TypeKind is TypeKind.Interface or TypeKind.TypeParameter)
                continue;

            targets ??= new List<TypeSymbol>();
            if (!Contains(targets, target))
                targets.Add(target);
        }
        return targets;
    }

    private static bool Contains(List<TypeSymbol> types, TypeSymbol candidate)
    {
        foreach (var type in types)
            if (SymbolEqualityComparer.Default.Equals(type, candidate))
                return true;
        return false;
    }

    private static NamedTypeSymbol? CommonBase(CommonTypeServices services, NamedTypeSymbol left, NamedTypeSymbol right)
    {
        // Mark each chain separately so malformed cycles terminate on either side.
        var visited = new Dictionary<NamedTypeSymbol, bool>(SymbolEqualityComparer.Default);
        for (var current = right; current is not null; current = current.BaseType)
        {
            if (!visited.TryAdd(current, false))
                break;
        }

        for (var current = left; current is not null; current = current.BaseType)
        {
            var shared = visited.TryGetValue(current, out var seenOnLeft);
            if (seenOnLeft)
                break;
            visited[current] = true;
            if (!shared || current.SpecialType == SpecialType.System_ValueType || current.TypeKind == TypeKind.Interface)
                continue;
            if (current.SpecialType == SpecialType.System_Object && (left.IsValueType || right.IsValueType))
                continue;
            if (services.CanAssign(current, left) && services.CanAssign(current, right))
                return current;
        }
        return null;
    }
}
