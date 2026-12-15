using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class DiscriminatedUnionConversion
{
    // An out slot must match the requested storage, including closed generic arguments.
    internal static MethodSymbol? FindExtractor(NamedTypeSymbol owner, TypeSymbol member)
    {
        foreach (var symbol in owner.GetMembers("TryGetValue"))
        {
            if (symbol is not MethodSymbol method || method.IsStatic ||
                method.DeclaredAccessibility != Accessibility.Public ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;

            if (method.Parameters is [{ RefKind: RefKind.Out } output] &&
                SymbolEqualityComparer.Default.Equals(output.GetByRefElementType(), member))
                return method;
        }

        return null;
    }
}
