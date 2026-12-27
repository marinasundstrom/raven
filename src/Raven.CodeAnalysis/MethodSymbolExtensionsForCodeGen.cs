using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis;

internal static class MethodSymbolCodeGenResolver
{
    internal static MethodInfo GetClrMethodInfo(MethodSymbol methodSymbol, CodeGenerator codeGen)
    {
        if (methodSymbol is null)
            throw new ArgumentNullException(nameof(methodSymbol));
        if (codeGen is null)
            throw new ArgumentNullException(nameof(codeGen));

        var useStableCache = CanUseStableMethodCache(methodSymbol);
        if (useStableCache && codeGen.TryGetRuntimeMethod(methodSymbol, out var cached))
            return cached;

        if (methodSymbol is AliasSymbol aliasSymbol &&
            aliasSymbol.UnderlyingSymbol is MethodSymbol underlyingMethod)
        {
            return codeGen.CacheRuntimeMethod(methodSymbol, GetClrMethodInfo(underlyingMethod, codeGen));
        }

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
            _ when methodSymbol.UnderlyingSymbol is MethodSymbol underlying &&
                   !ReferenceEquals(underlying, methodSymbol)
                => ResolveWrappedMethodInfo(methodSymbol, underlying, codeGen),
            _ => throw new InvalidOperationException($"Unsupported method symbol type '{methodSymbol.GetType()}'.")
        };

        var shouldSkipClosureFix =
            methodSymbol.UnderlyingSymbol is MethodSymbol &&
            methodSymbol.ContainingType is NamedTypeSymbol wrapperContainingType &&
            ContainsMethodOwnedTypeParameters(wrapperContainingType);

        // IMPORTANT: Reflection over TypeBuilderInstantiation can produce MethodInfo signatures
        // that still reference open generic parameters (!0/!1) in nested out/byref types.
        // That yields invalid IL when emitted (InvalidProgramException). Fix by mapping the
        // method from the generic type definition onto the constructed runtime type.
        if (!shouldSkipClosureFix)
            resolved = EnsureClosedConstructedMethodInfo(methodSymbol, resolved, codeGen);
        if (CodeGenFlags.PrintDebug)
        {
            PrintDebug(
                $"[CodeGen:Method] Resolved {methodSymbol} -> {resolved.DeclaringType?.FullName}::{resolved.Name} " +
                $"(containsGenericParameters={resolved.ContainsGenericParameters})");

            if (resolved.DeclaringType is { IsGenericType: true } declaringType)
            {
                var genericOwnerInfo = string.Join(
                    ", ",
                    declaringType.GetGenericArguments().Select(argument =>
                    {
                        if (!argument.IsGenericParameter)
                            return $"{argument} [owner=n/a]";

                        var owner = argument.IsGenericMethodParameter ? "method" : "type";
                        return $"{argument} [owner={owner}, pos={argument.GenericParameterPosition}]";
                    }));

                PrintDebug(
                    $"[CodeGen:Method] DeclaringTypeArgs {resolved.DeclaringType.FullName}::{resolved.Name} => {genericOwnerInfo}");
            }
        }

        if (useStableCache)
            return codeGen.CacheRuntimeMethod(methodSymbol, resolved);

        return resolved;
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

    private static bool CanUseStableMethodCache(MethodSymbol methodSymbol)
    {
        if (methodSymbol is ConstructedMethodSymbol or SubstitutedMethodSymbol)
            return false;

        if (methodSymbol.UnderlyingSymbol is MethodSymbol underlying &&
            !ReferenceEquals(underlying, methodSymbol))
        {
            return false;
        }

        return methodSymbol.ContainingType is not NamedTypeSymbol containingType ||
               !ContainsMethodOwnedTypeParameters(containingType);
    }

    private static MethodInfo ResolveWrappedMethodInfo(
        MethodSymbol wrapper,
        MethodSymbol underlying,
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

        if (ContainsMethodOwnedTypeParameters(containingType))
        {
            try
            {
                var projectedDeclaringType = containingClrType;
                if (resolvedUnderlying.DeclaringType is { IsGenericType: true } declaringType)
                {
                    var declaringTypeDefinition = declaringType.IsGenericTypeDefinition
                        ? declaringType
                        : declaringType.GetGenericTypeDefinition();

                    var projectedArguments = containingType.TypeArguments
                        .Select(argument =>
                        {
                            if (argument is TypeParameterSymbol typeParameter &&
                                typeParameter.OwnerKind == TypeParameterOwnerKind.Method &&
                                typeParameter.Ordinal >= 0)
                            {
                                if (codeGen.TryResolveRuntimeTypeParameter(typeParameter, RuntimeTypeUsage.MethodBody, out var resolvedType))
                                    return resolvedType;

                                return Type.MakeGenericMethodParameter(typeParameter.Ordinal);
                            }

                            return codeGen.RuntimeSymbolResolver.GetType(argument, treatUnitAsVoid: true, usage: RuntimeTypeUsage.MethodBody);
                        })
                        .ToArray();

                    if (declaringTypeDefinition.GetGenericArguments().Length == projectedArguments.Length)
                        projectedDeclaringType = declaringTypeDefinition.MakeGenericType(projectedArguments);
                }

                var projected = RuntimeMemberMapping.TryMapMethod(projectedDeclaringType, resolvedUnderlying);
                if (projected is not null)
                    return projected;
            }
            catch (NotSupportedException)
            {
            }
            catch (ArgumentException)
            {
            }
            catch (InvalidOperationException)
            {
            }
        }

        var mapped = RuntimeMemberMapping.TryMapMethod(containingClrType, resolvedUnderlying)
            ?? resolvedUnderlying;

        if (wrapper.IsGenericMethod && wrapper.TypeArguments.Length > 0 && mapped.IsGenericMethodDefinition)
        {
            var methodArguments = wrapper.TypeArguments
                .Select(arg =>
                {
                    if (arg is TypeParameterSymbol typeParameter &&
                        codeGen.TryResolveRuntimeTypeParameter(typeParameter, RuntimeTypeUsage.MethodBody, out var resolvedType))
                    {
                        return resolvedType;
                    }

                    return codeGen.RuntimeSymbolResolver.GetType(arg, treatUnitAsVoid: true, usage: RuntimeTypeUsage.MethodBody);
                })
                .ToArray();

            mapped = mapped.MakeGenericMethod(methodArguments);
        }

        return mapped;
    }

    private static bool ContainsMethodOwnedTypeParameters(NamedTypeSymbol type)
        => ContainsMethodOwnedTypeParameters(type, new HashSet<NamedTypeSymbol>(ReferenceEqualityComparer.Instance));

    private static bool ContainsMethodOwnedTypeParameters(
        NamedTypeSymbol type,
        HashSet<NamedTypeSymbol> visiting)
    {
        if (type is null)
            return false;
        if (!visiting.Add(type))
            return false;

        try
        {
            var typeArguments = TypeSubstitution.GetShallowTypeArguments(type);
            if (typeArguments.IsDefaultOrEmpty)
                return false;

            foreach (var argument in typeArguments)
            {
                if (argument is TypeParameterSymbol typeParameter &&
                    typeParameter.OwnerKind == TypeParameterOwnerKind.Method)
                {
                    return true;
                }

                if (argument is NamedTypeSymbol namedArgument &&
                    ContainsMethodOwnedTypeParameters(namedArgument, visiting))
                {
                    return true;
                }
            }

            return false;
        }
        finally
        {
            visiting.Remove(type);
        }
    }
    // --- Helper for fixing up open generic params in MethodInfo signatures (see GetClrMethodInfo) ---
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
        if (constructorSymbol is null)
            throw new ArgumentNullException(nameof(constructorSymbol));
        if (codeGen is null)
            throw new ArgumentNullException(nameof(codeGen));

        constructorSymbol = EnsureConstructedConstructor(constructorSymbol);

        if (codeGen.TryGetRuntimeConstructor(constructorSymbol, out var cached))
            return cached;

        var resolved = constructorSymbol switch
        {
            MethodSymbol wrapper when wrapper.UnderlyingSymbol is MethodSymbol underlying && !ReferenceEquals(underlying, wrapper)
                => ResolveWrappedConstructorInfo(wrapper, underlying, codeGen),
            AliasSymbol aliasSymbol when aliasSymbol.UnderlyingSymbol is MethodSymbol underlying
                => GetClrConstructorInfo(underlying, codeGen),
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
        {
            PrintDebug(
                $"[CodeGen:Ctor] Resolved {constructorSymbol} -> {resolved.DeclaringType?.FullName}::.ctor " +
                $"(containsGenericParameters={resolved.ContainsGenericParameters})");

            if (resolved.DeclaringType is { IsGenericType: true } declaringType)
            {
                var genericOwnerInfo = string.Join(
                    ", ",
                    declaringType.GetGenericArguments().Select(argument =>
                    {
                        if (!argument.IsGenericParameter)
                            return $"{argument} [owner=n/a]";

                        var owner = argument.IsGenericMethodParameter ? "method" : "type";
                        return $"{argument} [owner={owner}, pos={argument.GenericParameterPosition}]";
                    }));

                PrintDebug(
                    $"[CodeGen:Ctor] DeclaringTypeArgs {resolved.DeclaringType.FullName}::.ctor => {genericOwnerInfo}");
            }
        }
        return codeGen.CacheRuntimeConstructor(constructorSymbol, resolved);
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
                codeGen.GetMemberBuilder(sourceConstructor) is ConstructorInfo definitionConstructor)
            {
                try
                {
                    var projected = TypeBuilder.GetConstructor(containingClrType, definitionConstructor);
                    if (projected is not null)
                    {
                        if (CodeGenFlags.PrintDebug)
                            PrintDebug($"[CodeGen:Ctor] Wrapper source projection {wrapper} -> {projected.DeclaringType?.FullName}::.ctor");
                        return projected;
                    }
                }
                catch
                {
                    // Fall through to other wrapper resolution strategies.
                }
            }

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
        if (constructorSymbol is null)
            throw new ArgumentNullException(nameof(constructorSymbol));

        if (constructorSymbol is SubstitutedMethodSymbol || constructorSymbol is ConstructedMethodSymbol)
            return constructorSymbol;

        if (constructorSymbol.ContainingType is not ConstructedNamedTypeSymbol constructed)
            return constructorSymbol;

        return new SubstitutedMethodSymbol(constructorSymbol, constructed);
    }
}
