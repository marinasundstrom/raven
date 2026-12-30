using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly struct ExtensionReceiverInference(TypeInferenceServices? compilation, bool includeUserDefined)
{
    // Contextual argument hints must not widen a type fixed by an earlier argument.
    internal static ExtensionReceiverInference Exact => new(null, false);

    internal bool TryUnify(TypeSymbol parameter, TypeSymbol argument, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        parameter = Normalize(parameter);
        argument = Normalize(argument);
        if (parameter is TypeParameterSymbol variable)
            return Record(variable, argument, substitutions);

        if (parameter is NamedTypeSymbol named)
        {
            if (argument is NamedTypeSymbol actual)
            {
                if (TryNamed(named, actual, substitutions) || TryInterfaces(named, actual, substitutions))
                    return true;

                for (var parent = actual.BaseType; parent is not null; parent = parent.BaseType)
                {
                    if (TryNamed(named, parent, substitutions))
                        return true;
                }
                return false;
            }

            if (argument is ArrayTypeSymbol array)
            {
                if (array.IsSZArray && IsArrayCollection(named))
                {
                    var arguments = Arguments(named);
                    if (arguments.Length == 1 && TryUnify(arguments[0], array.ElementType, substitutions))
                        return true;
                }
                return TryInterfaces(named, array, substitutions);
            }

            if (argument.TryGetNullableUnderlyingType(out var underlying))
                return (underlying is NamedTypeSymbol plain && TryNamed(named, plain, substitutions)) ||
                    TryInterfaces(named, underlying, substitutions);
        }

        if (parameter is ArrayTypeSymbol expected && argument is ArrayTypeSymbol supplied)
            return expected.Rank == supplied.Rank && expected.IsSZArray == supplied.IsSZArray &&
                TryUnify(expected.ElementType, supplied.ElementType, substitutions);

        if (parameter.TryGetNullableUnderlyingType(out var element) && !ReferenceEquals(element, parameter))
        {
            if (argument.TryGetNullableUnderlyingType(out var value))
                return TryUnify(element, value, substitutions);
            return !argument.IsValueType && TryUnify(element, argument, substitutions);
        }

        return SymbolEqualityComparer.Default.Equals(parameter, argument);
    }

    private bool TryInterfaces(NamedTypeSymbol parameter, TypeSymbol argument, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        foreach (var candidate in argument.AllInterfaces)
        {
            if (TryNamed(parameter, candidate, substitutions))
                return true;
        }
        return false;
    }

    private bool TryNamed(NamedTypeSymbol parameter, NamedTypeSymbol argument, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (!SymbolEqualityComparer.Default.Equals(Definition(parameter), Definition(argument)))
            return false;

        var expected = Arguments(parameter);
        var actual = Arguments(argument);
        if (expected.Length != actual.Length)
            return false;
        if (expected.Length == 1)
            return TryUnify(expected[0], actual[0], substitutions);

        // A later argument can invalidate earlier bindings, including widened ones.
        // The usual empty map needs no snapshot.
        var saved = expected.Length > 1 && substitutions.Count != 0
            ? new Dictionary<TypeParameterSymbol, TypeSymbol>(substitutions, substitutions.Comparer)
            : null;
        for (var i = 0; i < expected.Length; i++)
        {
            if (TryUnify(expected[i], actual[i], substitutions))
                continue;

            substitutions.Clear();
            if (saved is not null)
            {
                foreach (var pair in saved)
                    substitutions.Add(pair.Key, pair.Value);
            }
            return false;
        }
        return true;
    }

    private bool Record(TypeParameterSymbol parameter, TypeSymbol argument, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (substitutions.TryGetValue(parameter, out var previous))
        {
            var existing = Normalize(previous);
            if (SymbolEqualityComparer.Default.Equals(existing, argument))
                return true;
            if (compilation is null)
                return false;
            if (compilation.ClassifyConversion(argument, existing, includeUserDefined).IsImplicit)
                return true;
            if (!compilation.ClassifyConversion(existing, argument, includeUserDefined).IsImplicit)
                return false;
        }

        substitutions[parameter] = argument;
        return true;
    }

    private TypeSymbol Normalize(TypeSymbol type) => type switch
    {
        LiteralTypeSymbol literal => literal.UnderlyingType,
        AddressTypeSymbol address when compilation is null => Normalize(address.ReferencedType),
        RefTypeSymbol reference when compilation is null => Normalize(reference.ElementType),
        _ => type
    };

    private TypeSymbol Definition(NamedTypeSymbol type) => compilation is null
        ? TypeSubstitution.GetDefinitionForSubstitution(type)
        : type.OriginalDefinition ?? type;

    private ImmutableArray<TypeSymbol> Arguments(NamedTypeSymbol type)
    {
        if (compilation is null)
            return TypeSubstitution.GetShallowTypeArguments(type);

        var arguments = type is ConstructedNamedTypeSymbol constructed
            ? constructed.GetExplicitTypeArgumentsForInference()
            : type.TypeArguments;
        return arguments.IsDefault ? ImmutableArray<TypeSymbol>.Empty : arguments;
    }

    private static bool IsArrayCollection(NamedTypeSymbol type)
    {
        var definition = type.ConstructedFrom ?? type;
        return definition.SpecialType is SpecialType.System_Collections_Generic_IEnumerable_T or
            SpecialType.System_Collections_Generic_ICollection_T or SpecialType.System_Collections_Generic_IList_T ||
            definition.Name is "IReadOnlyCollection" or "IReadOnlyList" && definition.ContainingType is null &&
            definition.ContainingNamespace is
            {
                Name: "Generic",
                ContainingNamespace: { Name: "Collections", ContainingNamespace: { Name: "System", ContainingNamespace.IsGlobalNamespace: true } }
            };
    }
}
