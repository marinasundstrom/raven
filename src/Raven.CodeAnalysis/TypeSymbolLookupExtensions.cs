namespace Raven.CodeAnalysis;

public static class TypeSymbolLookupExtensions
{
    public static MethodSymbol? GetMethodRecursive(this TypeSymbol type, string name, TypeSymbol returnType, TypeSymbol[] paramTypes)
    {
        for (TypeSymbol? owner = type; owner is not null; owner = owner.BaseType)
        {
            foreach (var member in owner.GetMembers(name))
            {
                if (member is MethodSymbol method && MatchesSignature(method, returnType, paramTypes))
                    return method;
            }
        }

        return null;
    }

    private static bool MatchesSignature(MethodSymbol method, TypeSymbol returnType, TypeSymbol[] paramTypes)
    {
        if (!SymbolEqualityComparer.Default.Equals(method.ReturnType, returnType))
            return false;

        var parameters = method.Parameters;
        if (parameters.Length != paramTypes.Length)
            return false;

        for (var i = 0; i < paramTypes.Length; i++)
        {
            if (!SymbolEqualityComparer.Default.Equals(parameters[i].Type, paramTypes[i]))
                return false;
        }

        return true;
    }

    [Flags]
    public enum MemberLookupFlags
    {
        None = 0,

        // What kinds of members to consider.
        Methods = 1 << 0,
        Properties = 1 << 1,
        Fields = 1 << 2,
        Types = 1 << 3,
        Events = 1 << 4,

        // Search behavior.
        IncludeBaseTypes = 1 << 16,

        // Convenience.
        AnyMember = Methods | Properties | Fields | Types | Events,

        Default = AnyMember | IncludeBaseTypes,
    }

    public static Symbol? GetFirstMemberRecursive(
        this TypeSymbol type,
        string name,
        MemberLookupFlags flags = MemberLookupFlags.Default,
        Func<Symbol, bool>? predicate = null)
    {
        var kinds = MemberKinds(flags);
        var includeBaseTypes = (flags & MemberLookupFlags.IncludeBaseTypes) != 0;
        for (TypeSymbol? owner = type; owner is not null; owner = owner.BaseType)
        {
            foreach (var member in owner.GetMembers(name))
            {
                if (IsAllowedKind(member, kinds) && predicate?.Invoke(member) != false)
                    return member;
            }

            if (!includeBaseTypes)
                break;
        }

        return null;
    }

    public static IEnumerable<Symbol> GetMembersRecursive(
        this TypeSymbol type,
        MemberLookupFlags flags = MemberLookupFlags.Default,
        Func<Symbol, bool>? predicate = null)
    {
        var kinds = MemberKinds(flags);
        var includeBaseTypes = (flags & MemberLookupFlags.IncludeBaseTypes) != 0;
        var yielded = new HashSet<Symbol>(SymbolEqualityComparer.Default);
        for (TypeSymbol? owner = type; owner is not null; owner = owner.BaseType)
        {
            foreach (var member in owner.GetMembers())
            {
                if (IsAllowedKind(member, kinds) && predicate?.Invoke(member) != false && yielded.Add(member))
                    yield return member;
            }

            if (!includeBaseTypes)
                break;
        }
    }

    private static MemberLookupFlags MemberKinds(MemberLookupFlags flags) =>
        (flags & MemberLookupFlags.AnyMember) == 0 ? MemberLookupFlags.AnyMember : flags;

    private static bool IsAllowedKind(Symbol member, MemberLookupFlags kinds) => member switch
    {
        MethodSymbol => (kinds & MemberLookupFlags.Methods) != 0,
        PropertySymbol => (kinds & MemberLookupFlags.Properties) != 0,
        FieldSymbol => (kinds & MemberLookupFlags.Fields) != 0,
        TypeSymbol => (kinds & MemberLookupFlags.Types) != 0,
        EventSymbol => (kinds & MemberLookupFlags.Events) != 0,
        _ => false,
    };
}
