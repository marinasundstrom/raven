using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class ImplicitReferenceConversion
{
    internal static bool Exists(StandardConversionServices host, TypeSymbol source, TypeSymbol destination)
    {
        if (source.IsValueType || destination.IsValueType ||
            source is NullableTypeSymbol && destination is not NullableTypeSymbol ||
            source.MetadataIdentityEquals(destination))
            return false;

        if (source is NamedTypeSymbol { TypeKind: TypeKind.Delegate } from &&
            destination is NamedTypeSymbol { TypeKind: TypeKind.Delegate } to &&
            from.OriginalDefinition is NamedTypeSymbol definition &&
            definition.MetadataIdentityEquals(to.OriginalDefinition))
            return DelegateArgumentsMatch(host, definition, from, to);

        if (destination is NamedTypeSymbol { TypeKind: TypeKind.Interface } contract)
            return SemanticFacts.ImplementsInterface(source, contract);

        if (source is TypeParameterSymbol parameter)
        {
            if (HasClassConstraint(parameter, destination))
                return true;

            var baseType = parameter.BaseType;
            return baseType is not null &&
                (baseType.MetadataIdentityEquals(destination) || SemanticFacts.IsDerivedFrom(baseType, destination));
        }

        return source.TypeKind == TypeKind.Interface && destination.SpecialType == SpecialType.System_Object ||
            SemanticFacts.IsDerivedFrom(source, destination);
    }

    private static bool DelegateArgumentsMatch(StandardConversionServices host, NamedTypeSymbol definition,
        NamedTypeSymbol source, NamedTypeSymbol destination)
    {
        var parameters = definition.TypeParameters;
        var inputs = source.TypeArguments;
        var outputs = destination.TypeArguments;
        if (parameters.Length != inputs.Length || parameters.Length != outputs.Length)
            return false;

        for (var i = 0; i < parameters.Length; i++)
        {
            var from = inputs[i];
            var to = outputs[i];
            if (SymbolEqualityComparer.Default.Equals(from, to))
                continue;

            var variance = parameters[i].Variance;
            if (variance == VarianceKind.None || from.IsValueType || to.IsValueType ||
                !StandardConversion.SupportsVariance(from) || !StandardConversion.SupportsVariance(to))
                return false;

            var conversion = variance == VarianceKind.Out
                ? host.ClassifyStandard(from, to)
                : host.ClassifyStandard(to, from);
            if (!conversion.IsImplicit || !(conversion.IsIdentity || conversion.IsReference))
                return false;
        }

        return true;
    }

    private static bool HasClassConstraint(TypeParameterSymbol source, TypeSymbol destination)
    {
        var pending = new Stack<TypeParameterSymbol>();
        var visited = new HashSet<TypeParameterSymbol>(SymbolEqualityComparer.Default);
        pending.Push(source);
        while (pending.TryPop(out var parameter))
        {
            if (!visited.Add(parameter))
                continue;

            foreach (var constraint in parameter.ConstraintTypes)
            {
                if (constraint is TypeParameterSymbol next)
                    pending.Push(next);
                else if (constraint is NamedTypeSymbol { TypeKind: TypeKind.Class } bound &&
                    (bound.MetadataIdentityEquals(destination) || SemanticFacts.IsDerivedFrom(bound, destination)))
                    return true;
            }
        }

        return false;
    }
}
