using System.Reflection;

namespace Raven.CodeAnalysis;

internal static class FrameworkProjectionSignatures
{
    internal static string GetSignature(MethodBase methodBase, bool includeContainingType)
    {
        var returnType = methodBase is MethodInfo methodInfo
            ? GetTypeName(methodInfo.ReturnType)
            : "System.Void";
        var owner = includeContainingType
            ? $"{methodBase.DeclaringType?.FullName}."
            : string.Empty;
        var parameters = string.Join(", ", methodBase.GetParameters().Select(GetParameterName));
        return $"{returnType} {owner}{methodBase.Name}({parameters})";
    }

    private static string GetParameterName(ParameterInfo parameter)
    {
        var prefix = parameter.IsOut
            ? "out "
            : parameter.IsIn
                ? "in "
                : parameter.ParameterType.IsByRef
                    ? "ref "
                    : string.Empty;
        return $"{prefix}{GetTypeName(parameter.ParameterType)}";
    }

    internal static string GetTypeName(Type type)
    {
        if (type.IsByRef)
            type = type.GetElementType()!;
        if (type.IsArray)
        {
            var rank = type.GetArrayRank();
            var dimensions = rank == 1 && !type.IsSZArray ? "*" : new string(',', rank - 1);
            return $"{GetTypeName(type.GetElementType()!)}[{dimensions}]";
        }
        if (!type.IsGenericType)
            return type.FullName ?? type.Name;

        return GetNamedTypeName(type.GetGenericTypeDefinition(), type.GetGenericArguments());
    }

    private static string GetNamedTypeName(Type definition, Type[] arguments)
    {
        var declaring = definition.DeclaringType;
        var name = declaring is null ? definition.FullName ?? definition.Name : definition.Name;
        var tick = name.IndexOf('`');
        if (tick >= 0)
            name = name[..tick];
        if (declaring is not null)
            name = $"{GetNamedTypeName(declaring, arguments)}+{name}";

        var inheritedArity = declaring?.GetGenericArguments().Length ?? 0;
        var arity = definition.GetGenericArguments().Length - inheritedArity;
        return arity == 0 ? name
            : $"{name}<{string.Join(", ", arguments.Skip(inheritedArity).Take(arity).Select(GetTypeName))}>";
    }
}
