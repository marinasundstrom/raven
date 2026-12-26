using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class SynthesizedMemberSignatures
{
    internal static MethodSymbol? FindRecordClone(NamedTypeSymbol? owner, string name)
    {
        if (owner is null)
            return null;

        foreach (var member in owner.GetMembers(name))
        {
            if (member is MethodSymbol method && !method.IsStatic && !method.IsGenericMethod &&
                method.Parameters.IsEmpty && method.DeclaredAccessibility == Accessibility.Public &&
                (method.IsVirtual || method.IsOverride || method.IsAbstract) && method.ReturnType.IsReferenceType)
                return method;
        }

        return null;
    }

    internal static MethodSymbol? FindAccessibleRecordCopyConstructor(NamedTypeSymbol owner, MethodSymbol source)
    {
        MethodSymbol? found = null;
        foreach (var candidate in owner.InstanceConstructors)
        {
            if (!HasRecordSelfSignature(candidate, owner) || !AccessibilityUtilities.IsAccessible(candidate, source))
                continue;
            if (found is not null)
                return null;

            found = candidate;
        }

        return found;
    }

    internal static bool HasRecordSelfSignature(MethodSymbol method, NamedTypeSymbol owner)
        => !method.IsStatic && !method.IsGenericMethod &&
           method.Parameters is [{ RefKind: RefKind.None } parameter] &&
           SymbolEqualityComparer.Default.Equals(StripAnnotation(parameter.Type), owner);

    internal static bool HasMethod(SourceNamedTypeSymbol type, string name, MethodKind kind, params TypeSymbol[] parameters)
    {
        foreach (var member in type.GetMembers(name))
        {
            if (member is MethodSymbol method && Matches(method, kind, parameters))
                return true;
        }

        return false;
    }

    internal static MethodSymbol? FindPrintMembers(NamedTypeSymbol? owner, TypeSymbol builderType)
    {
        if (owner is null)
            return null;

        foreach (var member in owner.GetMembers("PrintMembers"))
        {
            if (member is MethodSymbol { IsStatic: false, IsGenericMethod: false } method &&
                method.Parameters is [{ RefKind: RefKind.None } parameter] &&
                SymbolEqualityComparer.Default.Equals(parameter.Type, builderType))
                return method;
        }

        return null;
    }

    private static bool Matches(MethodSymbol method, MethodKind kind, TypeSymbol[] parameters)
    {
        if (method.MethodKind != kind || method.IsGenericMethod)
            return false;

        var inputs = method.Parameters;
        if (inputs.Length != parameters.Length)
            return false;

        for (var index = 0; index < inputs.Length; index++)
        {
            var input = inputs[index];
            if (input.RefKind != RefKind.None)
                return false;

            var actual = input.Type;
            var expected = parameters[index];
            if (kind == MethodKind.UserDefinedOperator)
            {
                actual = StripAnnotation(actual);
                expected = StripAnnotation(expected);
            }

            if (!SymbolEqualityComparer.Default.Equals(actual, expected))
                return false;
        }

        return true;
    }

    private static TypeSymbol StripAnnotation(TypeSymbol type)
    {
        while (type is NullableTypeSymbol { AbiProjection: NullableAbiProjection.AnnotatedUnderlyingType } nullable)
            type = nullable.UnderlyingType;
        return type;
    }
}
