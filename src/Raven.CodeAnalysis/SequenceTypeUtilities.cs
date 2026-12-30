using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class SequenceTypeUtilities
{
    public static TypeSymbol? TryGetElementType(SequenceTypeServices services, TypeSymbol type)
    {
        type = type.GetNonNullableType();
        if (type is LiteralTypeSymbol literal)
            type = literal.UnderlyingType;

        if (type is ArrayTypeSymbol arrayType)
            return arrayType.ElementType;

        if (type.SpecialType == SpecialType.System_String)
            return services.CharacterType;

        if (type is not NamedTypeSymbol namedType)
            return null;

        var synchronous = services.GetSequenceDefinition(asynchronous: false);
        var asynchronous = services.GetSequenceDefinition(asynchronous: true);
        var element = Match(namedType, synchronous, asynchronous);
        foreach (var candidate in namedType.AllInterfaces)
        {
            if (Match(candidate, synchronous, asynchronous) is not { } next)
                continue;

            if (element is not null && !SymbolEqualityComparer.Default.Equals(element, next))
                return null;

            element ??= next;
        }

        return element;
    }

    private static TypeSymbol? Match(NamedTypeSymbol candidate, NamedTypeSymbol? synchronous, NamedTypeSymbol? asynchronous)
    {
        var arguments = candidate.TypeArguments;
        if (arguments.Length != 1)
            return null;

        var definition = candidate.OriginalDefinition;
        return (synchronous is not null && SymbolEqualityComparer.Default.Equals(definition, synchronous)) ||
            (asynchronous is not null && SymbolEqualityComparer.Default.Equals(definition, asynchronous))
            ? arguments[0] : null;
    }
}
