using System;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis;

internal static class MethodSymbolCodeGenResolver
{
    internal static MethodInfo GetClrMethodInfo(MethodSymbol methodSymbol, CodeGenerator codeGen)
    {
        ArgumentNullException.ThrowIfNull(methodSymbol);
        ArgumentNullException.ThrowIfNull(codeGen);

        var underlying = methodSymbol.UnderlyingSymbol as MethodSymbol;
        if (methodSymbol is AliasSymbol && underlying is not null && !ReferenceEquals(underlying, methodSymbol))
            return GetClrMethodInfo(underlying, codeGen);

        var dependsOnMethod = RuntimeGenericScope.HasMethodParameter(methodSymbol.ContainingType);
        var stable = !dependsOnMethod && methodSymbol is not (ConstructedMethodSymbol or SubstitutedMethodSymbol) &&
            (underlying is null || ReferenceEquals(underlying, methodSymbol));
        if (stable && codeGen.TryGetRuntimeMethod(methodSymbol, out var cached))
            return cached;

        MethodInfo resolved = methodSymbol switch
        {
            NativeSelfMethodSymbol selfMethod
                => GetClrMethodInfo(selfMethod.AdapterMethod, codeGen),
            ProjectedMethodSymbol projectedMethod
                => GetClrMethodInfo(projectedMethod.AdapterMethod, codeGen),
            SourceMethodSymbol sourceMethod
                => ResolveSourceMethodInfo(sourceMethod, codeGen),
            SourceLambdaSymbol sourceLambda
                => ResolveSourceMethodInfo(sourceLambda, codeGen),
            SubstitutedMethodSymbol substitutedMethod
                => SubstitutedMemberCodeGenResolver.GetMethodInfo(substitutedMethod, codeGen),
            ConstructedMethodSymbol constructedMethod
                => ConstructedMethodCodeGenResolver.GetMethodInfo(constructedMethod, codeGen),
            PEMethodSymbol peMethod
                => ImportedMemberResolver.GetMethodInfo(peMethod, codeGen),
            _ when underlying is not null && !ReferenceEquals(underlying, methodSymbol)
                => ResolveWrappedMethodInfo(methodSymbol, underlying, dependsOnMethod, codeGen),
            _ => throw new InvalidOperationException($"Unsupported method symbol type '{methodSymbol.GetType()}'.")
        };

        // A wrapper can intentionally refer to the current method's slots.
        if (!dependsOnMethod || underlying is null)
            resolved = EnsureClosedConstructedMethodInfo(methodSymbol, resolved, codeGen);

        if (CodeGenFlags.PrintDebug)
            Trace("Method", methodSymbol, resolved);

        return stable ? codeGen.CacheRuntimeMethod(methodSymbol, resolved) : resolved;
    }

    private static MethodInfo ResolveSourceMethodInfo(MethodSymbol sourceMethod, CodeGenerator codeGen)
    {
        var builder = (MethodInfo)codeGen.GetMemberBuilder((SourceSymbol)sourceMethod);

        if (sourceMethod.ContainingType is not NamedTypeSymbol containingType ||
            !containingType.IsGenericType)
        {
            return builder;
        }

        var constructedDeclaringType = codeGen.RuntimeSymbolResolver.GetType(containingType, treatUnitAsVoid: true, usage: RuntimeTypeUsage.MethodBody);
        return RuntimeMemberMapping.TryMapMethod(constructedDeclaringType, builder) ?? builder;
    }

    private static MethodInfo ResolveWrappedMethodInfo(
        MethodSymbol wrapper,
        MethodSymbol underlying,
        bool dependsOnMethod,
        CodeGenerator codeGen)
    {
        var containingType = wrapper.ContainingType;
        var resolvedUnderlying = GetClrMethodInfo(underlying, codeGen);
        if (containingType is null)
            return resolvedUnderlying;

        var containingClrType = codeGen.RuntimeSymbolResolver.GetType(containingType, treatUnitAsVoid: true, usage: RuntimeTypeUsage.MethodBody);
        var directFromWrapper = RuntimeMemberLookup.TryResolveMethod(wrapper, containingClrType, codeGen);
        if (directFromWrapper is not null)
            return directFromWrapper;

        if (CodeGenFlags.PrintDebug && containingType.IsGenericType)
        {
            var args = string.Join(
                ", ",
                containingType.TypeArguments.Select(argument =>
                {
                    if (argument is TypeParameterSymbol typeParameter)
                        return $"{typeParameter.Name}[owner={typeParameter.OwnerKind}]";
                    return argument.ToDisplayString();
                }));
            PrintDebug($"[CodeGen:Method] Wrapper containing type {containingType} args=[{args}]");
        }

        if (dependsOnMethod && ProjectOwner(containingType, containingClrType, resolvedUnderlying, codeGen) is { } projected)
            return projected;

        var mapped = RuntimeMemberMapping.TryMapMethod(containingClrType, resolvedUnderlying) ?? resolvedUnderlying;
        if (wrapper.IsGenericMethod && !wrapper.TypeArguments.IsDefaultOrEmpty && mapped.IsGenericMethodDefinition)
            return mapped.MakeGenericMethod(ResolveArguments(wrapper.TypeArguments, false, codeGen));

        return mapped;
    }

    private static MethodInfo? ProjectOwner(NamedTypeSymbol containing, Type owner, MethodInfo original, CodeGenerator codeGen)
    {
        try
        {
            var projected = owner;
            if (original.DeclaringType is { IsGenericType: true } declaring)
            {
                var definition = declaring.IsGenericTypeDefinition ? declaring : declaring.GetGenericTypeDefinition();
                var arguments = containing.TypeArguments;
                if (definition.GetGenericArguments().Length == arguments.Length)
                    projected = definition.MakeGenericType(ResolveArguments(arguments, true, codeGen));
            }

            return RuntimeMemberMapping.TryMapMethod(projected, original);
        }
        catch (NotSupportedException)
        {
            return null;
        }
        catch (ArgumentException)
        {
            return null;
        }
        catch (InvalidOperationException)
        {
            return null;
        }
    }

    private static Type[] ResolveArguments(ImmutableArray<TypeSymbol> arguments, bool projectOwner, CodeGenerator codeGen)
    {
        var types = new Type[arguments.Length];
        for (var i = 0; i < arguments.Length; i++)
        {
            var argument = arguments[i];
            if (argument is TypeParameterSymbol parameter &&
                (!projectOwner || parameter is { OwnerKind: TypeParameterOwnerKind.Method, Ordinal: >= 0 }))
            {
                if (codeGen.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out var resolved))
                {
                    types[i] = resolved;
                    continue;
                }

                if (projectOwner)
                {
                    types[i] = Type.MakeGenericMethodParameter(parameter.Ordinal);
                    continue;
                }
            }

            types[i] = codeGen.RuntimeSymbolResolver.GetType(argument, true, RuntimeTypeUsage.MethodBody);
        }

        return types;
    }

    private static MethodInfo EnsureClosedConstructedMethodInfo(MethodSymbol methodSymbol, MethodInfo resolved, CodeGenerator codeGen)
    {
        if (!RuntimeGenericScope.NeedsClosureFix(resolved))
            return resolved;

        if (CodeGenFlags.PrintDebug)
        {
            PrintDebug(
                $"[CodeGen:Method] Generic closure fix needed for {methodSymbol} from " +
                $"{resolved.DeclaringType?.FullName}::{resolved.Name}");
        }

        // Prefer mapping onto the actual constructed runtime declaring type for the symbol.
        var constructedDeclaringType = methodSymbol.ContainingType is null
            ? null
            : TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(methodSymbol.ContainingType, codeGen);

        var mapped = RuntimeMemberMapping.TryMapMethod(constructedDeclaringType, resolved);

        if (mapped is not null && !RuntimeGenericScope.NeedsClosureFix(mapped))
        {
            if (CodeGenFlags.PrintDebug)
            {
                PrintDebug(
                    $"[CodeGen:Method] Generic closure fix mapped to {mapped.DeclaringType?.FullName}::{mapped.Name} " +
                    $"(containsGenericParameters={mapped.ContainsGenericParameters})");
            }
            return mapped;
        }

        if (CodeGenFlags.PrintDebug)
            PrintDebug($"[CodeGen:Method] Generic closure fix failed for {methodSymbol}, using original MethodInfo");

        return resolved;
    }

    internal static ConstructorInfo GetClrConstructorInfo(MethodSymbol constructorSymbol, CodeGenerator codeGen)
    {
        ArgumentNullException.ThrowIfNull(constructorSymbol);
        ArgumentNullException.ThrowIfNull(codeGen);

        constructorSymbol = EnsureConstructedConstructor(constructorSymbol);
        var stable = !RuntimeGenericScope.HasMethodParameter(constructorSymbol.ContainingType);
        if (stable && codeGen.TryGetRuntimeConstructor(constructorSymbol, out var cached))
            return cached;

        var resolved = constructorSymbol switch
        {
            MethodSymbol wrapper when wrapper.UnderlyingSymbol is MethodSymbol underlying && !ReferenceEquals(underlying, wrapper)
                => ResolveWrappedConstructorInfo(wrapper, underlying, codeGen),
            SourceMethodSymbol sourceConstructor
                => (ConstructorInfo)codeGen.GetMemberBuilder(sourceConstructor),
            SubstitutedMethodSymbol substitutedConstructor
                => SubstitutedMemberCodeGenResolver.GetConstructorInfo(substitutedConstructor, codeGen),
            ConstructedMethodSymbol constructedConstructor
                => RuntimeMemberLookup.GetConstructedConstructor(constructedConstructor, codeGen),
            PEMethodSymbol peConstructor => ImportedMemberResolver.GetConstructorInfo(peConstructor, codeGen),
            _ => throw new InvalidOperationException($"Unsupported constructor symbol type '{constructorSymbol.GetType()}'.")
        };

        resolved = RuntimeMemberLookup.EnsureClosedConstructor(constructorSymbol, resolved, codeGen);
        if (CodeGenFlags.PrintDebug)
            Trace("Ctor", constructorSymbol, resolved);

        return stable ? codeGen.CacheRuntimeConstructor(constructorSymbol, resolved) : resolved;
    }

    private static void Trace(string kind, MethodSymbol symbol, MethodBase member)
    {
        var owner = member.DeclaringType;
        PrintDebug($"[CodeGen:{kind}] Resolved {symbol} -> {owner?.FullName}::{member.Name} (containsGenericParameters={member.ContainsGenericParameters})");
        if (owner is { IsGenericType: true })
        {
            var details = string.Join(", ", owner.GetGenericArguments().Select(argument =>
            {
                if (!argument.IsGenericParameter)
                    return $"{argument} [owner=n/a]";

                var scope = argument.IsGenericMethodParameter ? "method" : "type";
                return $"{argument} [owner={scope}, pos={argument.GenericParameterPosition}]";
            }));
            PrintDebug($"[CodeGen:{kind}] DeclaringTypeArgs {owner.FullName}::{member.Name} => {details}");
        }
    }

    private static ConstructorInfo ResolveWrappedConstructorInfo(
        MethodSymbol wrapper,
        MethodSymbol underlying,
        CodeGenerator codeGen)
    {
        if (wrapper.ContainingType is not null)
        {
            var containingClrType = codeGen.RuntimeSymbolResolver.GetType(wrapper.ContainingType, treatUnitAsVoid: true, usage: RuntimeTypeUsage.MethodBody);

            if (wrapper.OriginalDefinition is SourceMethodSymbol sourceConstructor &&
                codeGen.GetMemberBuilder(sourceConstructor) is ConstructorInfo definitionConstructor &&
                RuntimeMemberMapping.TryMapConstructor(containingClrType, definitionConstructor) is { } projected)
                return projected;

            var directFromWrapper = RuntimeMemberLookup.TryResolveConstructor(wrapper, containingClrType, codeGen);
            if (directFromWrapper is not null)
            {
                if (CodeGenFlags.PrintDebug)
                    PrintDebug($"[CodeGen:Ctor] Wrapper signature match {wrapper} -> {directFromWrapper.DeclaringType?.FullName}::.ctor");
                return directFromWrapper;
            }
        }

        return GetClrConstructorInfo(underlying, codeGen);
    }

    private static MethodSymbol EnsureConstructedConstructor(MethodSymbol constructorSymbol)
    {
        if (constructorSymbol is SubstitutedMethodSymbol || constructorSymbol is ConstructedMethodSymbol)
            return constructorSymbol;

        if (constructorSymbol.ContainingType is not ConstructedNamedTypeSymbol constructed)
            return constructorSymbol;

        return new SubstitutedMethodSymbol(constructorSymbol, constructed);
    }
}
