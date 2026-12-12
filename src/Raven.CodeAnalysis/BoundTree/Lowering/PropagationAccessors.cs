using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class PropagationAccessors
{
    internal static MethodSymbol? Find(NamedTypeSymbol operand, TypeSymbol? caseType, string caseName, TypeSymbol? payload)
    {
        var expected = caseType?.GetNonNullableType();
        var value = payload?.GetNonNullableType();
        MethodSymbol? projected = null;
        MethodSymbol? direct = null;

        foreach (var member in operand.GetMembers("TryGetValue"))
        {
            if (member is not MethodSymbol method || method.IsStatic ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;

            var parameters = method.Parameters;
            if (parameters.IsDefaultOrEmpty || parameters.Length != 1 || parameters[0].RefKind != RefKind.Out)
                continue;

            var output = parameters[0].GetByRefElementType().GetNonNullableType();
            if (expected is not null && output.MetadataIdentityEquals(expected))
                return method;

            if (projected is null && (expected is not null || value is null) &&
                output.TryGetUnionCase() is { } variant && variant.Name == caseName &&
                (expected is null || UnionSymbolExtensions.MatchesOpenUnionMember(output, expected)))
                projected = method;

            if (direct is null && value is not null && output.MetadataIdentityEquals(value))
            {
                if (expected is null)
                    return method;
                direct = method;
            }
        }

        return projected ?? direct;
    }

    internal static bool CarriesPayload(TypeSymbol output, TypeSymbol payload)
        => output.GetNonNullableType().MetadataIdentityEquals(payload.GetNonNullableType());
}
