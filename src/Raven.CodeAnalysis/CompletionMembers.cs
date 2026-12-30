using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class CompletionMembers
{
    internal static int? GetDefaultCursorOffset(Symbol symbol, string insertionText)
        => symbol is MethodSymbol && insertionText.EndsWith("()", StringComparison.Ordinal)
            ? insertionText.Length - 1
            : null;

    internal static bool IsSuppressedCompletionMethod(MethodSymbol method)
    {
        if (method.MethodKind is MethodKind.Constructor or MethodKind.PropertyGet or MethodKind.PropertySet
            or MethodKind.EventAdd or MethodKind.EventRemove or MethodKind.EventRaise || method.IsConstructor)
            return true;

        var name = method.Name;
        return name is "Finalize" or ".ctor" or ".cctor" ||
            name.StartsWith("get_", StringComparison.Ordinal) ||
            name.StartsWith("set_", StringComparison.Ordinal) ||
            name.StartsWith("add_", StringComparison.Ordinal) ||
            name.StartsWith("remove_", StringComparison.Ordinal) ||
            name.StartsWith("op_", StringComparison.Ordinal);
    }

    internal static bool IsImportDirectiveTypeMemberCompletion(Symbol member)
        => member is NamespaceOrTypeSymbol or FieldSymbol { IsConst: true };

    internal static bool ShouldIncludeExtensionMethod(MethodSymbol method, string prefix)
    {
        var parameters = method.Parameters;
        if (parameters.IsDefaultOrEmpty)
            return false;

        // Broad receivers contribute only when the caller supplied a prefix.
        if (!string.IsNullOrEmpty(prefix))
            return true;

        return parameters[0].Type is not (null or TypeParameterSymbol or { SpecialType: SpecialType.System_Object });
    }

    internal static TypeSymbol? TryGetTypeAccessSymbol(Symbol? symbol, TypeSymbol? type)
        => symbol is TypeSymbol receiver && receiver is NamedTypeSymbol or TypeParameterSymbol &&
            type is not null && SymbolEqualityComparer.Default.Equals(receiver, type) ? receiver : null;

    internal static IEnumerable<Symbol> GetInstanceMembersIncludingBase(TypeSymbol type, bool forPattern = false)
    {
        var yielded = new HashSet<Symbol>(SymbolEqualityComparer.Default);
        foreach (var owner in GetOwners(type))
        {
            foreach (var member in owner.GetMembers())
            {
                if (member.IsStatic || !(forPattern ? IsReadablePatternMember(member) : IsInstanceCompletionMember(member)))
                    continue;

                if (yielded.Add(member))
                    yield return member;
            }
        }
    }

    private static IEnumerable<TypeSymbol> GetOwners(TypeSymbol type)
    {
        for (TypeSymbol? owner = type; owner is not null; owner = owner.BaseType)
            yield return owner;

        if (type is NamedTypeSymbol named)
        {
            foreach (var contract in named.AllInterfaces)
            {
                for (TypeSymbol? owner = contract; owner is not null; owner = owner.BaseType)
                    yield return owner;
            }
        }
    }

    private static bool IsReadablePatternMember(Symbol member)
        => member is FieldSymbol or PropertySymbol { GetMethod: not null, Parameters.Length: 0 };

    private static bool IsInstanceCompletionMember(Symbol member)
        => member.CanBeReferencedByName && member is MethodSymbol { AssociatedSymbol: null }
            or FieldSymbol { AssociatedSymbol: null } or PropertySymbol or EventSymbol;

    internal static bool IsTypeCompletionMember(Symbol member)
        => member.CanBeReferencedByName && (member is NamedTypeSymbol ||
            member.IsStatic && member is MethodSymbol { AssociatedSymbol: null }
                or FieldSymbol { AssociatedSymbol: null } or PropertySymbol or EventSymbol);

    internal static TypeSymbol UnwrapAliases(TypeSymbol type)
    {
        while (type.IsAlias && type.UnderlyingSymbol is TypeSymbol alias && !ReferenceEquals(type, alias))
            type = alias;

        return type;
    }
}
