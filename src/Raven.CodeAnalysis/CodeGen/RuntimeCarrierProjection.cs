using System;
using System.Reflection;

namespace Raven.CodeAnalysis.CodeGen;

internal static class RuntimeCarrierProjection
{
    internal static MethodInfo CloseMethod(Type carrier, MethodInfo method)
        => RuntimeMemberMapping.TryMapMethod(carrier, method) ?? method;

    internal static Type? TryGetOutLocalElementType(MethodInfo method, Type? carrier = null)
    {
        if (method.GetParameters() is not [{ ParameterType: var parameter }] ||
            !parameter.IsByRef || parameter.GetElementType() is not Type element)
            return null;

        var closed = CloseTypeFromMethodContext(element, method.DeclaringType);
        return carrier is null ? closed : CloseNestedCarrierCaseType(closed, carrier);
    }

    internal static Type CloseTypeFromMethodContext(Type type, Type? owner)
    {
        if (owner is not { IsGenericType: true, ContainsGenericParameters: false })
            return type;

        // Persisted builders can report ContainsGenericParameters=false even for
        // open slots. Walk the type and substitute only the owner arguments.
        return RuntimeTypeSubstitution.Apply(type, Type.EmptyTypes, owner.GetGenericArguments());
    }

    internal static Type CloseNestedCarrierCaseType(Type caseType, Type carrier)
    {
        if (!caseType.ContainsGenericParameters || !carrier.IsGenericType || carrier.ContainsGenericParameters)
            return caseType;

        const BindingFlags flags = BindingFlags.Public | BindingFlags.NonPublic;
        var name = caseType.Name;
        if (carrier.GetNestedType(name, flags) is Type exact)
            return TryClose(exact, carrier) ?? caseType;

        // Providers can encode the generic arity differently. Match the entire base name.
        var length = BaseNameLength(name);
        foreach (var nested in carrier.GetNestedTypes(flags))
        {
            var candidate = nested.Name;
            if (BaseNameLength(candidate) == length && string.CompareOrdinal(name, 0, candidate, 0, length) == 0 &&
                TryClose(nested, carrier) is Type closed)
                return closed;
        }

        return caseType;
    }

    private static int BaseNameLength(string name)
    {
        var separator = name.IndexOf('`');
        return separator < 0 ? name.Length : separator;
    }

    private static Type? TryClose(Type nested, Type carrier)
    {
        if (!nested.ContainsGenericParameters)
            return nested;

        var definition = nested.IsGenericTypeDefinition ? nested : nested.GetGenericTypeDefinition();
        var arguments = carrier.GetGenericArguments();
        return definition.GetGenericArguments().Length == arguments.Length
            ? definition.MakeGenericType(arguments)
            : null;
    }
}
