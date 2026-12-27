using System;
using System.Reflection;

namespace Raven.CodeAnalysis.CodeGen;

internal static class RuntimeGenericScope
{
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
