using System;
using System.Collections.Generic;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class RuntimeTypeParameterResolver
{
    internal static Type? Resolve(CodeGenerator generator, RuntimeGenericBindings bindings,
        HashSet<PETypeParameterIdentity> resolving, TypeParameterSymbol symbol,
        TypeParameterSymbol normalized, RuntimeTypeUsage usage)
    {
        var stack = bindings.GetStack(symbol);
        if (stack is { Count: > 0 })
        {
            var top = stack.Peek();
            if (usage != RuntimeTypeUsage.MethodBody || !top.IsSignatureType)
                return top;

            // A signature placeholder can shadow a concrete closure alias.
            foreach (var candidate in stack)
            {
                if (!candidate.IsSignatureType)
                    return candidate;
            }
        }

        // An ordinal match belongs to the current emission, not the requested symbol.
        if (normalized.OwnerKind == TypeParameterOwnerKind.Method &&
            ResolveCurrent(generator.CurrentEmittingMethod, bindings, normalized.Ordinal, usage) is { } current)
            return current;

        var resolved = normalized is PETypeParameterSymbol metadata
            ? ResolveMetadata(generator, resolving, metadata, usage)
            : null;
        if (resolved is null && !ReferenceEquals(normalized, symbol) && symbol is PETypeParameterSymbol direct)
            resolved = ResolveMetadata(generator, resolving, direct, usage);

        if (resolved is null && usage == RuntimeTypeUsage.Signature &&
            normalized.OwnerKind == TypeParameterOwnerKind.Method && normalized.Ordinal >= 0)
            resolved = Type.MakeGenericMethodParameter(normalized.Ordinal);

        // Caching replaces the stack. Preserve any scoped signature bindings.
        return resolved is not null && stack is not { Count: > 0 }
            ? generator.CacheRuntimeTypeParameter(symbol, resolved)
            : resolved;
    }

    private static Type? ResolveCurrent(MethodSymbol? method, RuntimeGenericBindings bindings,
        int ordinal, RuntimeTypeUsage usage)
    {
        if (method is null || method.TypeParameters.IsDefaultOrEmpty || (uint)ordinal >= (uint)method.TypeParameters.Length)
            return null;

        var stack = bindings.GetStack(method.TypeParameters[ordinal]);
        if (stack is not { Count: > 0 })
            return null;

        if (usage != RuntimeTypeUsage.MethodBody)
            return stack.Peek();

        Type? fallback = null;
        foreach (var candidate in stack)
        {
            if (candidate.IsSignatureType)
                continue;

            if (candidate.IsGenericMethodParameter)
                return candidate;

            fallback ??= candidate;
        }

        return fallback;
    }

    private static Type? ResolveMetadata(CodeGenerator generator, HashSet<PETypeParameterIdentity> resolving,
        PETypeParameterSymbol symbol, RuntimeTypeUsage usage)
    {
        if (!resolving.Add(symbol.MetadataIdentity))
            return null;

        try
        {
            var ordinal = symbol.Ordinal;
            if (symbol.OwnerKind == TypeParameterOwnerKind.Type &&
                symbol.DeclaringTypeParameterOwner is NamedTypeSymbol owner)
            {
                var runtime = generator.RuntimeSymbolResolver.GetType(owner, treatUnitAsVoid: true);
                if (!runtime.IsGenericType)
                    return null;

                var definition = runtime.IsGenericTypeDefinition ? runtime : runtime.GetGenericTypeDefinition();
                return Select(definition.GetGenericArguments(), ordinal, usage);
            }

            if (symbol.OwnerKind != TypeParameterOwnerKind.Method ||
                symbol.DeclaringMethodParameterOwner is not MethodSymbol method)
                return null;

            if (generator.TryGetRuntimeMethod(method, out var cached) &&
                MethodParameter(cached, ordinal, usage) is { } parameter)
                return parameter;

            try
            {
                return MethodParameter(generator.RuntimeSymbolResolver.GetMethodInfo(method), ordinal, usage);
            }
            catch (InvalidOperationException)
            {
                return null;
            }
        }
        finally
        {
            resolving.Remove(symbol.MetadataIdentity);
        }
    }

    private static Type? MethodParameter(MethodInfo method, int ordinal, RuntimeTypeUsage usage)
    {
        if (!method.IsGenericMethod)
            return null;

        var definition = method.IsGenericMethodDefinition ? method : method.GetGenericMethodDefinition();
        return Select(definition.GetGenericArguments(), ordinal, usage);
    }

    private static Type? Select(Type[] parameters, int ordinal, RuntimeTypeUsage usage)
    {
        if ((uint)ordinal >= (uint)parameters.Length)
            return null;

        var parameter = parameters[ordinal];
        return usage == RuntimeTypeUsage.MethodBody && parameter.IsSignatureType ? null : parameter;
    }
}
