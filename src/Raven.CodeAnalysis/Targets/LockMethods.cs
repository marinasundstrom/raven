using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Targets;

internal sealed record LockMethods(MethodSymbol Enter, MethodSymbol Exit)
{
    internal static LockMethods? Resolve(NamedTypeSymbol? monitor)
    {
        if (monitor is null || monitor.DeclaredAccessibility != Accessibility.Public)
            return null;

        var enter = Select(monitor.GetMembers("Enter"));
        var exit = Select(monitor.GetMembers("Exit"));
        return enter is null || exit is null ? null : new LockMethods(enter, exit);
    }

    private static MethodSymbol? Select(ImmutableArray<Symbol> members)
    {
        MethodSymbol? selected = null;
        foreach (var member in members)
        {
            if (member is not MethodSymbol method || !method.IsStatic || method.IsAbstract ||
                method.DeclaredAccessibility != Accessibility.Public || method.Arity != 0 ||
                method.ReturnType.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit) ||
                method.Parameters is not [{ RefKind: RefKind.None, Type.SpecialType: SpecialType.System_Object }])
                continue;

            if (selected is not null)
                return null;

            selected = method;
        }

        return selected;
    }
}
