using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;

public static class ExtensionPropertyReflection
{
    public sealed record ExtensionPropertyGroup(
        string Name,
        MethodInfo? GetMethod,
        MethodInfo? SetMethod);

    public static IReadOnlyList<ExtensionPropertyGroup> GroupByAccessorConvention(TypeInfo typeInfo)
    {
        // Match receiver/index signatures and value type as well as name and generic arity.
        var map = new Dictionary<(string? prefix, string name, int arity, string signature, string valueType), (MethodInfo? getter, MethodInfo? setter)>();

        foreach (var m in typeInfo.DeclaredMethods)
        {
            if (!m.IsSpecialName) // property accessors are SpecialName in IL
                continue;

            var (prefix, propName, kind) = TryParseAccessorName(m.Name);
            if (propName is null)
                continue;

            if (!m.IsStatic)
                continue;

            var parameters = m.GetParameters();
            if (kind == AccessorKind.Get && parameters.Length < 1)
                continue;
            if (kind == AccessorKind.Set && parameters.Length < 2)
                continue;

            var indexes = kind == AccessorKind.Get ? parameters : parameters.Take(parameters.Length - 1);
            var valueType = kind == AccessorKind.Get ? m.ReturnType : parameters[^1].ParameterType;
            var key = (prefix, propName, m.GetGenericArguments().Length,
                string.Join(",", indexes.Select(p => TypeKey(p.ParameterType))), TypeKey(valueType));

            map.TryGetValue(key, out var pair);
            if (kind == AccessorKind.Get)
                pair.getter ??= m;
            else
                pair.setter ??= m;

            map[key] = pair;
        }

        var list = new List<ExtensionPropertyGroup>(map.Count);
        foreach (var kv in map)
        {
            var name = kv.Key.name;
            var (getter, setter) = kv.Value;

            if (getter is null && setter is null)
                continue;

            list.Add(new ExtensionPropertyGroup(name, getter, setter));
        }

        return list;
    }

    private static string TypeKey(Type type)
    {
        if (type.IsGenericParameter) return (type.DeclaringMethod is null ? "!" : "!!") + type.GenericParameterPosition;
        if (type.IsByRef) return TypeKey(type.GetElementType()!) + "&";
        if (type.IsArray) return TypeKey(type.GetElementType()!) + "[" + type.GetArrayRank() + "]";
        if (type.IsGenericType) return type.GetGenericTypeDefinition().AssemblyQualifiedName + "<" + string.Join(",", type.GetGenericArguments().Select(TypeKey)) + ">";
        return type.AssemblyQualifiedName ?? type.FullName ?? type.Name;
    }

    private enum AccessorKind { Get, Set, None }

    private static (string? prefix, string? propName, AccessorKind kind) TryParseAccessorName(string methodName)
    {
        // Handles "get_Foo", "set_Foo", and "IFoo.get_Foo" / "IFoo.set_Foo"
        string? prefix = null;
        string simple = methodName;

        var lastDot = methodName.LastIndexOf('.');
        if (lastDot >= 0)
        {
            prefix = methodName[..lastDot];
            simple = methodName[(lastDot + 1)..];
        }

        const string get_ = "get_";
        const string set_ = "set_";

        if (simple.StartsWith(get_, StringComparison.Ordinal))
            return (prefix, simple[get_.Length..], AccessorKind.Get);

        if (simple.StartsWith(set_, StringComparison.Ordinal))
            return (prefix, simple[set_.Length..], AccessorKind.Set);

        return (null, null, AccessorKind.None);
    }
}
