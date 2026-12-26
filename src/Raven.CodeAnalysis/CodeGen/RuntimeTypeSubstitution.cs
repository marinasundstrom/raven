using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class RuntimeTypeSubstitution
{
    internal static Type Apply(Type type, Type[] methodArguments, Type[]? ownerArguments)
        => Substitute(type, methodArguments, ownerArguments, false);

    internal static Type ApplyStateMachine(Type type, Type?[] slots)
        => Substitute(type, slots, null, true);

    internal static bool IsVector(ArrayTypeSymbol array)
        => array is PEArrayTypeSymbol pe ? pe.GetTypeInfo().IsSZArray : array.Rank == 1;

    internal static Type MakeArray(ArrayTypeSymbol array, Type element)
        => IsVector(array) ? element.MakeArrayType() : element.MakeArrayType(array.Rank);

    internal static Type WithElement(Type type, Type element)
    {
        if (type.IsByRef)
            return element.MakeByRefType();

        if (type.IsPointer)
            return element.MakePointerType();

        return type.IsSZArray ? element.MakeArrayType() : element.MakeArrayType(type.GetArrayRank());
    }

    private static Type Substitute(Type type, Type?[] slots, Type[]? ownerArguments, bool stateMachine)
    {
        if (type.IsGenericParameter)
        {
            var position = type.GenericParameterPosition;
            // Signature placeholders expose slot kind but can throw on DeclaringMethod.
            if (stateMachine || type.IsGenericMethodParameter)
            {
                if (position >= 0 && position < slots.Length && slots[position] is Type replacement)
                    return replacement;

                return type;
            }

            if (ownerArguments is not Type[] owners || owners.Length == 0)
                return type;

            if (type.DeclaringType is Type owner)
            {
                var definition = owner.IsGenericTypeDefinition ? owner : owner.GetGenericTypeDefinition();
                var index = Array.IndexOf(definition.GetGenericArguments(), type);
                if (index >= 0 && index < owners.Length)
                    position = index;
            }

            if (position < 0 || position >= owners.Length)
                return type;

            // Owner arguments are simultaneous substitutions. Reapplying the same
            // mapping to a replacement can recurse forever on Pair<U, T>.
            var mapped = owners[position];
            return Substitute(mapped, slots, null, false);
        }

        if (type.IsArray || type.IsByRef || type.IsPointer)
        {
            var element = type.GetElementType() ?? throw new InvalidOperationException("Missing runtime element type.");
            var substituted = Substitute(element, slots, ownerArguments, stateMachine);
            if (ReferenceEquals(element, substituted))
                return type;

            return WithElement(type, substituted);
        }

        if (!type.IsGenericType)
            return type;

        var arguments = type.GetGenericArguments();
        Type[]? updated = null;
        for (var i = 0; i < arguments.Length; i++)
        {
            var argument = arguments[i];
            var result = Substitute(argument, slots, ownerArguments, stateMachine);
            if (ReferenceEquals(result, argument))
                continue;

            updated ??= (Type[])arguments.Clone();
            updated[i] = result;
        }

        if (updated is not Type[] replacements)
            return type;

        var generic = type.IsGenericTypeDefinition ? type : type.GetGenericTypeDefinition();
        return generic.MakeGenericType(replacements);
    }
}
