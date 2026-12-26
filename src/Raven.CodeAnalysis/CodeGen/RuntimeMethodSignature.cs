using System;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// Compare CLI signatures across reflection contexts. Generic slot names and
// assembly instances can differ between a reference assembly and its runtime.
internal static class RuntimeMethodSignature
{
    internal static bool MatchesDefinition(MethodInfo runtime, PEMethodSymbol symbol)
    {
        if (symbol.ReflectionMethodBase is MethodInfo metadata)
            return Matches(runtime, metadata);

        if (runtime.Name != symbol.MetadataName || runtime.IsStatic != symbol.IsStatic ||
            runtime.IsGenericMethod != symbol.IsGenericMethod)
            return false;

        if (runtime.IsGenericMethod && runtime.GetGenericArguments().Length != symbol.TypeParameters.Length)
            return false;

        var parameters = runtime.GetParameters();
        var expected = symbol.Parameters;
        if (parameters.Length != expected.Length)
            return false;

        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            var target = expected[i];
            if (target.RefKind == RefKind.Out && !parameter.IsOut)
                return false;

            var type = parameter.ParameterType;
            if (RefKindFacts.IsByRef(target.RefKind))
            {
                if (!type.IsByRef || !MatchesElement(type, target.GetByRefElementType()))
                    return false;
            }
            else if (!MatchesSymbol(type, target.Type))
            {
                return false;
            }
        }

        return MatchesSymbol(runtime.ReturnType, symbol.ReturnType);
    }

    internal static bool Matches(MethodInfo runtime, MethodInfo metadata)
    {
        if (runtime.Name != metadata.Name || runtime.IsStatic != metadata.IsStatic ||
            runtime.IsGenericMethod != metadata.IsGenericMethod)
            return false;

        if (runtime.IsGenericMethod && runtime.GetGenericArguments().Length != metadata.GetGenericArguments().Length)
            return false;

        var parameters = runtime.GetParameters();
        var expected = metadata.GetParameters();
        if (parameters.Length != expected.Length)
            return false;

        for (var i = 0; i < parameters.Length; i++)
        {
            if (!MatchesType(parameters[i].ParameterType, expected[i].ParameterType))
                return false;
        }

        return MatchesType(runtime.ReturnType, metadata.ReturnType);
    }

    internal static bool SameArrayShape(Type left, Type right)
    {
        return left.IsArray && right.IsArray && left.IsSZArray == right.IsSZArray &&
            left.GetArrayRank() == right.GetArrayRank();
    }

    internal static bool MatchesType(Type left, Type right)
    {
        if (left == right)
            return true;

        if (left.IsByRef || right.IsByRef)
            return left.IsByRef && right.IsByRef && MatchesElements(left, right);

        if (left.IsPointer || right.IsPointer)
            return left.IsPointer && right.IsPointer && MatchesElements(left, right);

        if (left.IsArray || right.IsArray)
            return SameArrayShape(left, right) && MatchesElements(left, right);

        if (left.IsGenericParameter || right.IsGenericParameter)
        {
            return left.IsGenericParameter && right.IsGenericParameter &&
                left.GenericParameterPosition == right.GenericParameterPosition &&
                left.IsGenericMethodParameter == right.IsGenericMethodParameter;
        }

        if (left.IsGenericType != right.IsGenericType)
            return false;

        if (!left.IsGenericType)
            return SameName(left, right);

        if (!SameName(left.GetGenericTypeDefinition(), right.GetGenericTypeDefinition()))
            return false;

        var arguments = left.GetGenericArguments();
        var expected = right.GetGenericArguments();
        if (arguments.Length != expected.Length)
            return false;

        for (var i = 0; i < arguments.Length; i++)
        {
            if (!MatchesType(arguments[i], expected[i]))
                return false;
        }

        return true;
    }

    private static bool MatchesElements(Type left, Type right)
    {
        return left.GetElementType() is Type first && right.GetElementType() is Type second &&
            MatchesType(first, second);
    }

    private static bool MatchesElement(Type runtime, TypeSymbol symbol)
    {
        return runtime.GetElementType() is Type element && MatchesSymbol(element, symbol);
    }

    private static bool SameName(Type left, Type right)
    {
        if (left == right)
            return true;

        if (left.FullName is string leftName && right.FullName is string rightName)
            return leftName == rightName;

        if (left.Name != right.Name || left.Namespace != right.Namespace)
            return false;

        var owner = left.DeclaringType;
        var other = right.DeclaringType;
        if (owner is Type declaring && other is Type expected)
            return SameName(declaring, expected);

        return owner is null && other is null;
    }

    internal static bool MatchesSymbol(Type runtime, TypeSymbol symbol)
    {
        if (symbol is ArrayTypeSymbol array)
        {
            if (!runtime.IsArray || runtime.GetArrayRank() != array.Rank)
                return false;

            var vector = array is PEArrayTypeSymbol pe ? pe.GetTypeInfo().IsSZArray : array.Rank == 1;
            return runtime.IsSZArray == vector && MatchesElement(runtime, array.ElementType);
        }

        if (symbol is PointerTypeSymbol pointer)
            return runtime.IsPointer && MatchesElement(runtime, pointer.PointedAtType);

        if (symbol is RefTypeSymbol reference)
            return runtime.IsByRef && MatchesElement(runtime, reference.ElementType);

        if (symbol is TypeParameterSymbol parameter)
        {
            return runtime.IsGenericParameter && runtime.GenericParameterPosition == parameter.Ordinal &&
                runtime.IsGenericMethodParameter == (parameter.OwnerKind == TypeParameterOwnerKind.Method);
        }

        if (symbol is not NamedTypeSymbol named)
            return (runtime.FullName ?? runtime.Name) == symbol.ToDisplayString();

        var definition = named.OriginalDefinition ?? named;
        var arguments = named.TypeArguments;
        var name = definition.ToFullyQualifiedMetadataName();
        if (arguments.IsDefaultOrEmpty)
            return !runtime.IsGenericType && (runtime.FullName ?? runtime.Name) == name;

        if (!runtime.IsGenericType || runtime.GetGenericTypeDefinition().FullName != name)
            return false;

        var actual = runtime.GetGenericArguments();
        if (actual.Length != arguments.Length)
            return false;

        for (var i = 0; i < actual.Length; i++)
        {
            if (!MatchesSymbol(actual[i], arguments[i]))
                return false;
        }

        return true;
    }
}
