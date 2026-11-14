using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class ReflectionTypeExtensions
{
    /// <summary>True if this Type represents a constructed core System.Nullable&lt;T&gt;.</summary>
    public static bool IsNullableValueType(this Type t)
    {
        if (!t.IsConstructedGenericType || !t.IsValueType)
            return false;

        // Runtime Type objects and MetadataLoadContext Type objects cannot be
        // compared by identity. Keep the open definition available as a named
        // generic type, and reject user-defined namesakes outside the core.
        var definition = t.GetGenericTypeDefinition();
        return definition.FullName == "System.Nullable`1" &&
               definition.Assembly == definition.BaseType?.Assembly;
    }

    /// <summary>
    /// True when reflection generic args include inherited outer args and we must rebuild the chain.
    /// </summary>
    public static bool RequiresNestedChainResolution(this Type t)
        => t.IsNested && (
               t.IsGenericType
            || t.ContainsGenericParameters
            || (t.DeclaringType?.IsGenericType ?? false)
           );

    /// <summary>The declaring type chain from outermost -> innermost (includes this type).</summary>
    public static IReadOnlyList<Type> DeclaringTypeChain(this Type t)
    {
        var chain = new List<Type>();
        for (Type? cur = t; cur is not null; cur = cur.DeclaringType)
            chain.Add(cur);
        chain.Reverse();
        return chain;
    }

    /// <summary>Simple runtime name without generic arity tick (e.g. "Ok`2" -> "Ok").</summary>
    public static string SimpleName(this Type t)
    {
        var name = t.Name;
        var tick = name.IndexOf('`');
        return tick >= 0 ? name[..tick] : name;
    }

    /// <summary>Total arity according to reflection (includes inherited outer args for nested types).</summary>
    public static int TotalRuntimeArity(this Type t)
    {
        if (!t.IsGenericType && !t.IsGenericTypeDefinition) return 0;
        var def = t.IsGenericTypeDefinition ? t : t.GetGenericTypeDefinition();
        return def.GetGenericArguments().Length;
    }

    /// <summary>
    /// Declared arity for this level in the source sense:
    /// for nested types, subtract declaring total arity.
    /// </summary>
    public static int DeclaredArity(this Type t)
    {
        if (!t.IsGenericType && !t.IsGenericTypeDefinition) return 0;

        var total = t.TotalRuntimeArity();
        var decl = t.DeclaringType;
        var declTotal = decl is null ? 0 : decl.TotalRuntimeArity();
        return Math.Max(0, total - declTotal);
    }

    /// <summary>Returns (simpleName, declaredArity) for nested matching.</summary>
    public static (string name, int declaredArity) NestedNameAndDeclaredArity(this Type t)
        => (t.SimpleName(), t.DeclaredArity());
}
