using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

// A successful receiver match. Construct only after the binder checks accessibility.
internal readonly struct ExtensionReceiverConstruction(
    ExtensionConstraintServices services,
    TypeSymbol? receiver,
    TypeSymbol? staticParameter,
    MethodSymbol? matchedMethod,
    Dictionary<TypeParameterSymbol, TypeSymbol>? inferred)
{
    internal MethodSymbol ConstructMethod(MethodSymbol method)
        => TryConstruct(method) ?? method;

    internal PropertySymbol ConstructProperty(PropertySymbol property)
    {
        if (receiver is null || receiver.TypeKind == TypeKind.Error ||
            (staticParameter is null && !property.IsExtensionProperty))
            return property;

        var getter = property.GetMethod;
        var setter = property.SetMethod;
        var constructedGet = getter is null ? null : TryConstruct(getter);
        var constructedSet = setter is null ? null : TryConstruct(setter);
        if (constructedGet is null && constructedSet is null)
            return property;

        return new ConstructedExtensionPropertySymbol(property, constructedGet ?? getter, constructedSet ?? setter);
    }

    private MethodSymbol? TryConstruct(MethodSymbol method)
    {
        if (receiver is null || receiver.TypeKind == TypeKind.Error)
            return null;

        var definition = method.OriginalDefinition ?? method;
        var owner = definition.ContainingType;
        if (staticParameter is not null && owner is null)
            return null;

        var parameters = definition.TypeParameters;
        var constructMethod = !parameters.IsDefaultOrEmpty;
        if (!constructMethod)
        {
            if (staticParameter is not null)
                owner = owner?.ConstructedFrom as NamedTypeSymbol ?? owner;
            if (owner is null || !owner.IsGenericType)
                return null;

            parameters = owner.TypeParameters;
            if (parameters.IsDefaultOrEmpty)
                return null;
        }

        // Partial matches, projected definitions and sibling accessors need their own inference.
        var substitutions = ReferenceEquals(matchedMethod, definition)
            ? inferred
            : Infer(definition, receiver);
        if (substitutions is null || substitutions.Count < parameters.Length)
            return null;

        var arguments = new TypeSymbol[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
        {
            if (!substitutions.TryGetValue(parameters[i], out var argument))
                return null;
            arguments[i] = argument;
        }

        if (constructMethod)
            return definition.Construct(arguments);

        if (owner?.Construct(arguments) is not NamedTypeSymbol constructed)
            return null;

        foreach (var member in constructed.GetMembers(method.Name))
        {
            if (member is MethodSymbol candidate &&
                SymbolEqualityComparer.Default.Equals(candidate.OriginalDefinition ?? candidate, definition))
                return candidate;
        }
        return null;
    }

    private Dictionary<TypeParameterSymbol, TypeSymbol>? Infer(MethodSymbol definition, TypeSymbol actual)
    {
        var parameter = staticParameter;
        if (parameter is null && !MethodParameterQueries.TryGetType(definition, 0, out parameter))
            return null;
        if (parameter.TypeKind == TypeKind.Error)
            return null;

        var substitutions = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        if (!new ExtensionReceiverInference(services, includeUserDefined: true).TryUnify(parameter, actual, substitutions))
            return null;

        return new ExtensionReceiverApplicability(services).SatisfiesConstraints(definition, substitutions)
            ? substitutions
            : null;
    }
}
