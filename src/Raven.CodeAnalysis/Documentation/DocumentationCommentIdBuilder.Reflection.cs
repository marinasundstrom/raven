using System.Reflection;
using System.Text;

namespace Raven.CodeAnalysis.Documentation;

internal static partial class DocumentationCommentIdBuilder
{
    public static string GetTypeMemberId(Type type)
        => "T:" + GetTypeName(type);

    public static string GetMethodMemberId(MethodBase method)
    {
        if (method.DeclaringType is not Type declaringType)
            return string.Empty;

        var builder = new StringBuilder();
        builder.Append("M:");
        builder.Append(GetTypeName(declaringType));
        builder.Append('.');
        builder.Append(GetMethodName(method));
        AppendParameterList(builder, method.GetParameters().Select(static p => (Type: p.ParameterType, IsByRef: p.ParameterType.IsByRef)));

        if ((method.Name is "op_Implicit" or "op_Explicit") && method.IsSpecialName && method is MethodInfo methodInfo)
        {
            builder.Append('~');
            builder.Append(GetParameterTypeName(methodInfo.ReturnType));
        }

        return builder.ToString();
    }

    public static string GetPropertyMemberId(PropertyInfo property)
    {
        if (property.DeclaringType is not Type declaringType)
            return string.Empty;

        var builder = new StringBuilder();
        builder.Append("P:");
        builder.Append(GetTypeName(declaringType));
        builder.Append('.');
        builder.Append(property.Name.Replace('.', '#'));
        AppendParameterList(builder, property.GetIndexParameters().Select(static p => (Type: p.ParameterType, IsByRef: p.ParameterType.IsByRef)));
        return builder.ToString();
    }

    public static string GetFieldMemberId(FieldInfo fieldInfo)
    {
        if (fieldInfo.DeclaringType is not Type declaringType)
            return string.Empty;

        return $"F:{GetTypeName(declaringType)}.{fieldInfo.Name.Replace('.', '#')}";
    }

    public static string GetEventMemberId(EventInfo eventInfo)
    {
        if (eventInfo.DeclaringType is not Type declaringType)
            return string.Empty;

        return $"E:{GetTypeName(declaringType)}.{eventInfo.Name.Replace('.', '#')}";
    }

    private static string GetMethodName(MethodBase method)
    {
        if (method.IsConstructor)
            return method.IsStatic ? "#cctor" : "#ctor";

        var name = method.Name.Replace('.', '#');
        if (method.IsGenericMethod)
            name += "``" + method.GetGenericArguments().Length;

        return name;
    }

    private static void AppendParameterList(StringBuilder builder, IEnumerable<(Type Type, bool IsByRef)> parameters)
    {
        var parameterArray = parameters.ToArray();
        if (parameterArray.Length == 0)
            return;

        builder.Append('(');
        for (var i = 0; i < parameterArray.Length; i++)
        {
            if (i > 0)
                builder.Append(',');

            var parameterType = parameterArray[i].Type;
            if (parameterArray[i].IsByRef)
            {
                builder.Append(GetParameterTypeName(parameterType.GetElementType()!));
                builder.Append('@');
            }
            else
            {
                builder.Append(GetParameterTypeName(parameterType));
            }
        }

        builder.Append(')');
    }

    private static string GetTypeName(Type type)
    {
        if (type.IsGenericParameter)
            return type.DeclaringMethod is null
                ? "`" + type.GenericParameterPosition
                : "``" + type.GenericParameterPosition;

        if (type.IsNested && type.DeclaringType is Type declaringType)
            return GetTypeName(declaringType) + "." + GetTypeNameSegment(type, includeGenericArity: true);

        return string.IsNullOrEmpty(type.Namespace)
            ? GetTypeNameSegment(type, includeGenericArity: true)
            : type.Namespace + "." + GetTypeNameSegment(type, includeGenericArity: true);
    }

    private static string GetParameterTypeName(Type type)
    {
        if (type.IsByRef)
            return GetParameterTypeName(type.GetElementType()!) + "@";

        if (type.IsPointer)
            return GetParameterTypeName(type.GetElementType()!) + "*";

        if (type.IsArray)
        {
            var elementType = GetParameterTypeName(type.GetElementType()!);
            if (type.IsSZArray)
                return elementType + "[]";

            return elementType + "[" + string.Join(",", Enumerable.Repeat("0:", type.GetArrayRank())) + "]";
        }

        if (type.IsGenericParameter)
            return type.DeclaringMethod is null
                ? "`" + type.GenericParameterPosition
                : "``" + type.GenericParameterPosition;

        if (!type.IsGenericType)
            return GetTypeName(type);

        var genericTypeDefinition = type.GetGenericTypeDefinition();
        var typeArguments = type.GetGenericArguments();
        var formattedArguments = string.Join(",", typeArguments.Select(GetParameterTypeName));
        return $"{GetParameterTypeDefinitionName(genericTypeDefinition)}{{{formattedArguments}}}";
    }

    private static string GetParameterTypeDefinitionName(Type type)
    {
        if (type.IsNested && type.DeclaringType is Type declaringType)
            return GetParameterTypeDefinitionName(declaringType) + "." + GetTypeNameSegment(type, includeGenericArity: false);

        return string.IsNullOrEmpty(type.Namespace)
            ? GetTypeNameSegment(type, includeGenericArity: false)
            : type.Namespace + "." + GetTypeNameSegment(type, includeGenericArity: false);
    }

    private static string GetTypeNameSegment(Type type, bool includeGenericArity)
    {
        var name = type.Name;
        var tickIndex = name.IndexOf('`');
        if (tickIndex >= 0 && !includeGenericArity)
            return name[..tickIndex];

        return name;
    }
}
