using System;
using System.Collections.Generic;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class RuntimeGenericScope
{
    internal static bool HasMethodParameter(TypeSymbol? type)
        => HasMethodParameter(type, null);

    private static bool HasMethodParameter(TypeSymbol? type, HashSet<TypeSymbol>? visiting)
    {
        switch (type)
        {
            case TypeParameterSymbol parameter:
                return parameter.OwnerKind == TypeParameterOwnerKind.Method;
            case ArrayTypeSymbol array:
                return HasMethodParameter(array.ElementType, visiting);
            case PointerTypeSymbol pointer:
                return HasMethodParameter(pointer.PointedAtType, visiting);
            case AddressTypeSymbol address:
                return HasMethodParameter(address.ReferencedType, visiting);
            case RefTypeSymbol reference:
                return HasMethodParameter(reference.ElementType, visiting);
            case NullableTypeSymbol nullable:
                return HasMethodParameter(nullable.UnderlyingType, visiting);
            case NamedTypeSymbol named:
                var arguments = TypeSubstitution.GetShallowTypeArguments(named);
                var owner = named.ContainingType;
                if (arguments.IsDefaultOrEmpty && owner is null)
                    return false;

                visiting ??= new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance);
                if (!visiting.Add(named))
                    return false;

                if (!arguments.IsDefaultOrEmpty)
                {
                    foreach (var argument in arguments)
                    {
                        if (HasMethodParameter(argument, visiting))
                            return true;
                    }
                }

                return HasMethodParameter(owner, visiting);
            default:
                return false;
        }
    }

    internal static bool NeedsClosureFix(MethodBase member)
    {
        // A method slot can appear in its signature, but not in the owner
        // we are projecting onto the current runtime type.
        if (member.DeclaringType is { IsGenericType: true } owner && ContainsMethodSlot(owner))
            return true;

        if (member.IsGenericMethod)
            return false;

        foreach (var parameter in member.GetParameters())
        {
            if (ContainsMethodSlot(parameter.ParameterType))
                return true;
        }

        return member is MethodInfo method && ContainsMethodSlot(method.ReturnType);
    }

    internal static bool ContainsMethodSlot(Type type)
    {
        if (type.IsGenericParameter)
            return type.IsGenericMethodParameter;

        if (type.IsByRef || type.IsPointer || type.IsArray)
            return type.GetElementType() is { } element && ContainsMethodSlot(element);

        if (type.IsGenericType)
        {
            foreach (var argument in type.GetGenericArguments())
            {
                if (ContainsMethodSlot(argument))
                    return true;
            }
        }

        return false;
    }
}
