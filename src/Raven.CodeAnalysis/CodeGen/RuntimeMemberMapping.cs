using System;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

// Preserve the selected overload when changing the arguments of its declaring type.
internal static class RuntimeMemberMapping
{
    internal static MethodInfo? TryMapMethod(Type? owner, MethodInfo method)
        => TryMap(owner, method) as MethodInfo;

    internal static ConstructorInfo? TryMapConstructor(Type owner, ConstructorInfo constructor)
        => TryMap(owner, constructor) as ConstructorInfo;

    private static MethodBase? TryMap(Type? owner, MethodBase member)
    {
        if (owner is null)
            return null;

        var source = member.DeclaringType;
        if (owner == source)
            return member;
        if (source is null || !source.IsGenericType || !owner.IsGenericType)
            return null;

        try
        {
            var definition = source.GetGenericTypeDefinition();
            var target = owner.GetGenericTypeDefinition();
            var constructed = member is MethodInfo { IsConstructedGenericMethod: true };
            var original = constructed ? ((MethodInfo)member).GetGenericMethodDefinition() : member;
            MethodBase? mapped;
            if (definition == target)
            {
                mapped = Project(owner, original);
            }
            else
            {
                // Reference assemblies and runtime implementations can use different tokens.
                if (!RuntimeMethodSignature.MatchesType(definition, target))
                    return null;

                var open = OnDefinition(definition, original);
                var match = FindEquivalent(target, open);
                mapped = match is null ? null : Project(owner, match);
            }

            if (constructed && mapped is MethodInfo { IsGenericMethodDefinition: true } generic)
                return generic.MakeGenericMethod(member.GetGenericArguments());

            return mapped;
        }
        catch (ArgumentException)
        {
            return null;
        }
        catch (InvalidOperationException)
        {
            return null;
        }
        catch (NotSupportedException)
        {
            return null;
        }
    }

    private static MethodBase OnDefinition(Type definition, MethodBase member)
        => definition == member.DeclaringType
            ? member
            : (MethodBase)definition.GetMemberWithSameMetadataDefinitionAs(member);

    private static MethodBase Project(Type owner, MethodBase member)
    {
        if (owner == member.DeclaringType)
            return member;

        try
        {
            return (MethodBase)owner.GetMemberWithSameMetadataDefinitionAs(member);
        }
        catch (NotSupportedException)
        {
            // An unfinished constructed type cannot enumerate its members.
            var open = OnDefinition(owner.GetGenericTypeDefinition(), member);
            return open is MethodInfo method
                ? TypeBuilder.GetMethod(owner, method)
                : TypeBuilder.GetConstructor(owner, (ConstructorInfo)open);
        }
    }

    private static MethodBase? FindEquivalent(Type target, MethodBase original)
    {
        var flags = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.DeclaredOnly |
            (original.IsStatic ? BindingFlags.Static : BindingFlags.Instance);
        if (original is MethodInfo method)
        {
            foreach (var member in target.GetMember(method.Name, MemberTypes.Method, flags))
            {
                if (member is MethodInfo candidate && RuntimeMethodSignature.Matches(candidate, method))
                    return candidate;
            }
        }
        else
        {
            var expected = original.GetParameters();
            foreach (var constructor in target.GetConstructors(flags))
            {
                if (MatchesParameters(constructor.GetParameters(), expected))
                    return constructor;
            }
        }

        return null;
    }

    private static bool MatchesParameters(ParameterInfo[] actual, ParameterInfo[] expected)
    {
        if (actual.Length != expected.Length)
            return false;

        for (var i = 0; i < actual.Length; i++)
        {
            if (actual[i].IsOut != expected[i].IsOut ||
                !RuntimeMethodSignature.MatchesType(actual[i].ParameterType, expected[i].ParameterType))
                return false;
        }

        return true;
    }
}
