using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ExtensionConstraintServices : TypeInferenceServices, MethodConstraintServices
{
    void ResolveConstraints(ImmutableArray<TypeParameterSymbol> parameters);

    TypeSymbol SubstituteConstraint(TypeSymbol constraint, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions);
}

internal readonly struct ExtensionReceiverApplicability(ExtensionConstraintServices services)
{
    internal ExtensionReceiverConstruction? MatchProperty(PropertySymbol property, TypeSymbol? receiver, bool partialMatch)
    {
        var accessor = property.GetMethod ?? property.SetMethod;
        return accessor is not null && SymbolExtensions.GetExtensionMemberKind(accessor) == ExtensionMemberKind.Instance
            ? MatchMethod(accessor, receiver, partialMatch)
            : null;
    }

    internal ExtensionReceiverConstruction? MatchMethod(MethodSymbol method, TypeSymbol? receiver, bool partialMatch)
    {
        if (partialMatch || receiver is null || receiver.TypeKind == TypeKind.Error)
            return new(services, receiver, null, null, null);

        return MethodParameterQueries.TryGetType(method, 0, out var parameter)
            ? Match(method, parameter, receiver, isStatic: false)
            : null;
    }

    internal ExtensionReceiverConstruction? MatchStatic(Symbol member, TypeSymbol? receiver, bool partialMatch)
    {
        var parameter = member.GetExtensionReceiverType();
        if (parameter is null)
            return null;

        return partialMatch || receiver is null || receiver.TypeKind == TypeKind.Error
            ? new(services, receiver, parameter, null, null)
            : Match(member, parameter, receiver, isStatic: true);
    }

    private ExtensionReceiverConstruction? Match(Symbol member, TypeSymbol parameter, TypeSymbol receiver, bool isStatic)
    {
        var staticParameter = isStatic ? parameter : null;
        if (parameter.TypeKind == TypeKind.Error)
            return new(services, receiver, staticParameter, null, null);

        if (!ContainsTypeParameters(parameter, null))
        {
            if (!SymbolEqualityComparer.Default.Equals(parameter, receiver))
            {
                var conversion = services.ClassifyConversion(receiver, parameter, includeUserDefined: false);
                if (!conversion.Exists || !conversion.IsImplicit)
                    return null;
            }
            return new(services, receiver, staticParameter, member as MethodSymbol, null);
        }

        var substitutions = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        if (!new ExtensionReceiverInference(services, includeUserDefined: true).TryUnify(parameter, receiver, substitutions))
            return null;

        var method = member switch
        {
            MethodSymbol candidate => candidate,
            PropertySymbol property => property.GetMethod ?? property.SetMethod,
            _ => null
        };
        return SatisfiesConstraints(method, substitutions)
            ? new(services, receiver, staticParameter, method, substitutions)
            : null;
    }

    internal bool SatisfiesConstraints(MethodSymbol? method, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (method is null || substitutions.Count == 0)
            return true;

        var definition = method.OriginalDefinition ?? method;
        if (definition.ContainingType is { } container && !CheckParameters(container.TypeParameters, substitutions))
            return false;

        return CheckParameters(definition.TypeParameters, substitutions);
    }

    private bool CheckParameters(ImmutableArray<TypeParameterSymbol> parameters, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (parameters.IsDefaultOrEmpty)
            return true;

        services.ResolveConstraints(parameters);
        foreach (var parameter in parameters)
        {
            if (!substitutions.TryGetValue(parameter, out var argument))
                continue;

            var kind = parameter.ConstraintKind;
            if (SemanticFacts.MayBeRefLike(argument) && (kind & TypeParameterConstraintKind.AllowByRefLike) == 0)
                return false;
            if ((kind & TypeParameterConstraintKind.FunctionType) != 0 && !SemanticFacts.SatisfiesFunctionTypeConstraint(argument))
                return false;
            if ((kind & TypeParameterConstraintKind.ReferenceType) != 0 && !SemanticFacts.SatisfiesReferenceTypeConstraint(argument))
                return false;
            if ((kind & TypeParameterConstraintKind.ValueType) != 0 && !SemanticFacts.SatisfiesValueTypeConstraint(argument))
                return false;
            if ((kind & TypeParameterConstraintKind.NotNull) != 0 && !SemanticFacts.SatisfiesNotNullConstraint(argument))
                return false;
            if ((kind & TypeParameterConstraintKind.Constructor) != 0 && !SemanticFacts.SatisfiesConstructorConstraint(argument))
                return false;
            if ((kind & TypeParameterConstraintKind.TypeConstraint) == 0)
                continue;

            foreach (var constraint in parameter.ConstraintTypes)
            {
                var bound = services.SubstituteConstraint(constraint, substitutions);
                if (bound is TypeParameterSymbol pending && !substitutions.ContainsKey(pending))
                    continue;
                if (bound is not ErrorTypeSymbol && !services.SatisfiesTypeConstraint(argument, bound))
                    return false;
            }
        }
        return true;
    }

    private static bool ContainsTypeParameters(TypeSymbol type, HashSet<TypeSymbol>? visited)
    {
        if (type is TypeParameterSymbol)
            return true;

        if (type is NamedTypeSymbol named)
        {
            var arguments = named is ConstructedNamedTypeSymbol constructed
                ? constructed.GetExplicitTypeArgumentsForInference()
                : named.TypeArguments;
            if (arguments.IsDefaultOrEmpty)
                return false;

            visited ??= new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance);
            if (!visited.Add(type))
                return false;

            foreach (var argument in arguments)
            {
                if (ContainsTypeParameters(argument, visited))
                    return true;
            }
            return false;
        }

        var element = type switch
        {
            ArrayTypeSymbol array => array.ElementType,
            NullableTypeSymbol nullable => nullable.UnderlyingType,
            _ => null
        };
        if (element is null)
            return false;

        visited ??= new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance);
        return visited.Add(type) && ContainsTypeParameters(element, visited);
    }
}
