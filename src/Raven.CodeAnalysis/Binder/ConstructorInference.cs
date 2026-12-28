using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class ConstructorInference
{
    // An open definition can expose no arguments or its own parameters as placeholders.
    internal static bool IsOpen(NamedTypeSymbol type)
    {
        if (!type.IsGenericType)
            return false;
        var arguments = type.TypeArguments;
        if (arguments.IsDefaultOrEmpty)
            return true;
        var parameters = type.TypeParameters;
        if (parameters.IsDefaultOrEmpty || parameters.Length != arguments.Length)
            return false;
        for (var i = 0; i < arguments.Length; i++)
        {
            if (arguments[i] is not TypeParameterSymbol argument || !SymbolExtensions.HaveEquivalentTypeParameterIdentity(argument, parameters[i]))
                return false;
        }
        return true;
    }

    private static NamedTypeSymbol Definition(NamedTypeSymbol type) => type.OriginalDefinition as NamedTypeSymbol ?? type;

    private static bool Equivalent(TypeSymbol left, TypeSymbol right) =>
        left is TypeParameterSymbol a && right is TypeParameterSymbol b
            ? SymbolExtensions.HaveEquivalentTypeParameterIdentity(a, b)
            : SymbolEqualityComparer.Default.Equals(left, right);

    internal static NamedTypeSymbol? FromTarget(NamedTypeSymbol type, TypeSymbol? target)
    {
        if (!type.IsGenericType || type.TypeParameters.IsDefaultOrEmpty ||
            target is not NamedTypeSymbol named || named.TypeKind == TypeKind.Error)
            return null;

        var definition = Definition(type);
        if (SymbolEqualityComparer.Default.Equals(definition, Definition(named)))
        {
            // A method's T is a valid substitution for Box<T>, even when the names coincide.
            var arguments = named.TypeArguments;
            if (arguments.IsDefaultOrEmpty || arguments.Length != type.TypeParameters.Length || IsOpen(named))
                return null;
            foreach (var argument in arguments)
            {
                if (argument.TypeKind == TypeKind.Error)
                    return null;
            }
            return named;
        }

        if (type.TryGetUnionCase()?.Union is not NamedTypeSymbol owner)
            return null;
        var carrier = named.TryGetUnion() as NamedTypeSymbol ?? named.TryGetUnionCase()?.Union as NamedTypeSymbol;
        if (carrier is null || !SymbolEqualityComparer.Default.Equals(Definition(owner), Definition(carrier)))
            return null;
        var projected = ProjectCase(definition, carrier);
        return Equivalent(projected, type) ? null : projected;
    }

    internal static NamedTypeSymbol ProjectCase(NamedTypeSymbol type, NamedTypeSymbol carrier)
    {
        if (!type.IsGenericType || type.TypeParameters.IsDefaultOrEmpty || type.TryGetUnionCase() is not { } variant)
            return type;
        var slots = (carrier.TryGetUnion() ?? carrier).TypeParameters;
        var arguments = carrier.TypeArguments;
        if (slots.IsDefaultOrEmpty || arguments.IsDefaultOrEmpty)
            return type;

        var parameters = type.TypeParameters;
        var projected = new TypeSymbol[parameters.Length];
        var changed = false;
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            if (UnionFacts.TryProjectCaseTypeParameterFromUnionArguments(variant, parameter, slots, arguments, out var mapped))
            {
                projected[i] = mapped;
                if (!Equivalent(mapped, parameter))
                    changed = true;
            }
            else
                projected[i] = parameter;
        }
        return changed ? (NamedTypeSymbol)type.Construct(projected) : type;
    }

    internal static NamedTypeSymbol? FromArguments(ConstructorAccessibility host, NamedTypeSymbol type, BoundArgument[] arguments)
    {
        if (arguments.Length == 0 || !type.IsGenericType || type.TypeParameters.IsDefaultOrEmpty)
            return null;
        // Match unsubstituted signatures even when an earlier target supplied type arguments.
        var definition = Definition(type);
        var candidates = ConstructorCandidateLookup.ForBinding(host, definition.Constructors);
        if (candidates.IsDefaultOrEmpty)
            return null;

        var parameters = type.TypeParameters;
        var current = type.TypeArguments;
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        foreach (var candidate in candidates)
        {
            map.Clear();
            if (!Match(parameters, candidate.Parameters, arguments, map))
                continue;
            var projected = new TypeSymbol[parameters.Length];
            var changed = false;
            for (var i = 0; i < parameters.Length; i++)
            {
                var parameter = parameters[i];
                var original = current.IsDefaultOrEmpty ? parameter : current[i];
                var value = map.TryGetValue(parameter, out var replacement) ? replacement : original;
                // Never resolve an overload against a partially inferred open constructor.
                if (value is TypeParameterSymbol placeholder && SymbolExtensions.HaveEquivalentTypeParameterIdentity(placeholder, parameter))
                {
                    changed = false;
                    break;
                }
                projected[i] = value;
                if (!Equivalent(original, value))
                    changed = true;
            }
            if (changed)
                return (NamedTypeSymbol)definition.Construct(projected);
        }
        return null;
    }

    private static bool Match(ImmutableArray<TypeParameterSymbol> variables, ImmutableArray<ParameterSymbol> parameters,
        BoundArgument[] arguments, Dictionary<TypeParameterSymbol, TypeSymbol> map)
    {
        if (parameters.IsDefaultOrEmpty)
            return false;
        for (var i = 0; i < arguments.Length; i++)
        {
            var argument = arguments[i];
            if (argument.Type is not { } type || type.TypeKind == TypeKind.Error)
                continue;
            var index = string.IsNullOrEmpty(argument.Name) ? i : OverloadArgumentMapper.FindParameterIndex(parameters, argument.Name);
            if (index >= parameters.Length && parameters[^1].IsVarParams && argument.Expression is BoundFunctionExpression)
                index = parameters.Length - 1;
            if (index < 0 || index >= parameters.Length)
                return false;
            var parameter = parameters[index];
            var pattern = parameter.Type;
            if (argument.Expression is BoundFunctionExpression lambda)
            {
                if (parameter.IsVarParams && !argument.IsSpread)
                    pattern = ParamsArgumentBinding.ElementType(pattern) ?? pattern;
                if (!Function(variables, pattern, lambda, map))
                    return false;
            }
            else if (!Unify(variables, pattern, type, map))
                return false;
        }
        return map.Count > 0;
    }

    private static bool Function(ImmutableArray<TypeParameterSymbol> variables, TypeSymbol pattern,
        BoundFunctionExpression lambda, Dictionary<TypeParameterSymbol, TypeSymbol> map)
    {
        if (pattern is NullableTypeSymbol nullable)
            pattern = nullable.UnderlyingType;
        if (pattern is not NamedTypeSymbol named)
            return false;
        var target = named.TypeKind == TypeKind.Delegate ? named :
            ExpressionTreeTypes.TryGetDelegateType(named, out var inner) ? inner : null;
        if (target?.GetDelegateInvokeMethod() is not { } invoke)
            return false;
        var inputs = invoke.Parameters;
        var index = 0;
        foreach (var parameter in lambda.Parameters)
        {
            if (index >= inputs.Length)
                return false;
            if (parameter.Type.TypeKind != TypeKind.Error && !Unify(variables, inputs[index].Type, parameter.Type, map))
                return false;
            index++;
        }
        return index == inputs.Length &&
            (lambda.ReturnType.TypeKind == TypeKind.Error || Unify(variables, invoke.ReturnType, lambda.ReturnType, map));
    }

    private static bool Unify(ImmutableArray<TypeParameterSymbol> variables, TypeSymbol pattern, TypeSymbol value,
        Dictionary<TypeParameterSymbol, TypeSymbol> map)
    {
        pattern = pattern.UnwrapLiteralType() ?? pattern;
        value = value.UnwrapLiteralType() ?? value;
        switch (pattern)
        {
            case TypeParameterSymbol parameter when variables.Contains(parameter, SymbolEqualityComparer.Default):
                if (map.TryGetValue(parameter, out var previous))
                    return SymbolEqualityComparer.Default.Equals(previous, value);
                map.Add(parameter, value);
                return true;
            case NullableTypeSymbol nullable:
                return Unify(variables, nullable.UnderlyingType, value is NullableTypeSymbol wrapped ? wrapped.UnderlyingType : value, map);
            case RefTypeSymbol reference when value is RefTypeSymbol otherRef:
                return Unify(variables, reference.ElementType, otherRef.ElementType, map);
            case AddressTypeSymbol address when value is AddressTypeSymbol otherAddress:
                return Unify(variables, address.ReferencedType, otherAddress.ReferencedType, map);
            case ArrayTypeSymbol array when value is ArrayTypeSymbol otherArray:
                return array.Rank == otherArray.Rank && array.IsSZArray == otherArray.IsSZArray &&
                    Unify(variables, array.ElementType, otherArray.ElementType, map);
            case NamedTypeSymbol named when value is NamedTypeSymbol actual &&
                SymbolEqualityComparer.Default.Equals(Definition(named), Definition(actual)):
                var expected = named.TypeArguments;
                var supplied = actual.TypeArguments;
                if (!expected.IsDefaultOrEmpty && !supplied.IsDefaultOrEmpty && expected.Length == supplied.Length)
                {
                    for (var i = 0; i < expected.Length; i++)
                    {
                        if (!Unify(variables, expected[i], supplied[i], map))
                            return false;
                    }
                }
                break;
        }
        // Conversion checking belongs to overload resolution.
        return true;
    }
}
