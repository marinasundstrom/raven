using System;
using System.Collections.Generic;
using System.Collections.Immutable;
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
                => ResolveRuntimeMethodInfo(peMethod, codeGen),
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

                        var owner = argument.DeclaringMethod is null ? "type" : "method";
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
        return TryMapToConstructedDeclaringType(constructedDeclaringType, builder)
            ?? TryMapByGenericDefinitionSearch(constructedDeclaringType, builder)
            ?? builder;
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
        var directFromWrapper = TryResolveMethodBySymbolSignature(wrapper, containingClrType, codeGen);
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
                var definitionMethod = resolvedUnderlying;
                if (definitionMethod.DeclaringType is not null &&
                    definitionMethod.DeclaringType.IsGenericType &&
                    !definitionMethod.DeclaringType.IsGenericTypeDefinition)
                {
                    var definitionType = definitionMethod.DeclaringType.GetGenericTypeDefinition();
                    definitionMethod = definitionType
                        .GetMethods(BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static)
                        .FirstOrDefault(candidate => MethodShapeEquals(candidate, resolvedUnderlying))
                        ?? definitionMethod;
                }

                var projectedDeclaringType = containingClrType;
                if (definitionMethod.DeclaringType is { IsGenericType: true } declaringType)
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

                var directMatch = projectedDeclaringType
                    .GetMethods(BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static)
                    .FirstOrDefault(candidate => MethodShapeEquals(candidate, definitionMethod));
                if (directMatch is not null)
                    return directMatch;

                var methodProjectedToWrapperType = TypeBuilder.GetMethod(projectedDeclaringType, definitionMethod);
                if (methodProjectedToWrapperType is not null)
                    return methodProjectedToWrapperType;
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

        var mapped = TryMapToConstructedDeclaringType(containingClrType, resolvedUnderlying)
            ?? TryMapByGenericDefinitionSearch(containingClrType, resolvedUnderlying)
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
        if (!NeedsGenericClosureFix(resolved))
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

        var mapped = TryMapToConstructedDeclaringType(constructedDeclaringType, resolved)
            ?? TryMapByGenericDefinitionSearch(constructedDeclaringType, resolved);

        if (mapped is not null && !NeedsGenericClosureFix(mapped))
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

    private static bool NeedsGenericClosureFix(MethodInfo mi)
    {
        if (HasMethodScopedGenericLeak(mi))
            return true;

        foreach (var p in mi.GetParameters())
        {
            var pt = p.ParameterType;
            if (HasInvalidGenericScopeInType(pt, allowMethodGeneric: mi.IsGenericMethod))
                return true;

            if (pt.IsByRef)
            {
                var et = pt.GetElementType();
                if (et is not null && HasInvalidGenericScopeInType(et, allowMethodGeneric: mi.IsGenericMethod))
                    return true;
            }
        }

        var rt = mi.ReturnType;
        if (HasInvalidGenericScopeInType(rt, allowMethodGeneric: mi.IsGenericMethod))
            return true;

        if (rt.IsByRef)
        {
            var et = rt.GetElementType();
            if (et is not null && HasInvalidGenericScopeInType(et, allowMethodGeneric: mi.IsGenericMethod))
                return true;
        }

        return false;
    }

    private static bool HasMethodScopedGenericLeak(MethodInfo mi)
    {
        var declaringType = mi.DeclaringType;
        if (declaringType is null)
            return false;

        if (!declaringType.IsGenericType)
            return false;

        foreach (var argument in declaringType.GetGenericArguments())
        {
            if (argument.IsGenericParameter && argument.DeclaringMethod is not null)
                return true;
        }

        return false;
    }

    private static bool HasInvalidGenericScopeInType(Type type, bool allowMethodGeneric)
    {
        if (type.IsByRef || type.IsPointer || type.IsArray)
        {
            var elementType = type.GetElementType();
            return elementType is not null && HasInvalidGenericScopeInType(elementType, allowMethodGeneric);
        }

        if (type.IsGenericParameter)
            return !allowMethodGeneric && type.DeclaringMethod is not null;

        if (!type.IsGenericType)
            return false;

        foreach (var argument in type.GetGenericArguments())
        {
            if (HasInvalidGenericScopeInType(argument, allowMethodGeneric))
                return true;
        }

        return false;
    }

    private static MethodInfo? TryMapToConstructedDeclaringType(Type? constructedDeclaringType, MethodInfo resolved)
    {
        if (constructedDeclaringType is null)
            return null;

        // If already mapped to the constructed declaring type, nothing to do.
        if (resolved.DeclaringType == constructedDeclaringType)
            return resolved;

        if (constructedDeclaringType.IsGenericType)
        {
            try
            {
                var definitionMethod = resolved;
                if (definitionMethod.DeclaringType is not null &&
                    definitionMethod.DeclaringType.IsGenericType &&
                    !definitionMethod.DeclaringType.IsGenericTypeDefinition)
                {
                    var definitionType = definitionMethod.DeclaringType.GetGenericTypeDefinition();
                    definitionMethod = definitionType
                        .GetMethods(BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static)
                        .FirstOrDefault(candidate => MethodShapeEquals(candidate, resolved))
                        ?? definitionMethod;
                }

                var mapped = TypeBuilder.GetMethod(constructedDeclaringType, definitionMethod);
                if (mapped is not null)
                    return mapped;
            }
            catch
            {
                // Fall through to the existing mapping strategies.
            }
        }

        // The problematic cases are typically TypeBuilderInstantiation (constructed generic types
        // in a dynamic module). Prefer mapping the method from the generic type definition onto
        // the constructed runtime type.
        static bool IsDynamicAssembly(Type type)
        {
            try
            {
                return type.Assembly.IsDynamic;
            }
            catch (NotSupportedException)
            {
                // Signature placeholder types (e.g., Type.MakeGenericMethodParameter)
                // do not expose Assembly metadata.
                return false;
            }
        }

        if (IsDynamicAssembly(constructedDeclaringType))
        {
            try
            {
                // TypeBuilder.GetMethod expects a MethodInfo from the generic type definition.
                var def = resolved;

                if (def.DeclaringType is not null &&
                    def.DeclaringType.IsGenericType &&
                    !def.DeclaringType.IsGenericTypeDefinition)
                {
                    var defType = def.DeclaringType.GetGenericTypeDefinition();
                    def = defType
                        .GetMethods(BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static)
                        .FirstOrDefault(m => MethodShapeEquals(m, resolved))
                        ?? def;
                }

                // IMPORTANT: Use the overload that takes `Type` (works for TypeBuilderInstantiation).
                var mapped = TypeBuilder.GetMethod(constructedDeclaringType, def);
                if (CodeGenFlags.PrintDebug)
                {
                    PrintDebug(
                        $"[CodeGen:Method] TryMapToConstructedDeclaringType(dynamic) {resolved.DeclaringType?.FullName}::{resolved.Name} -> " +
                        $"{mapped?.DeclaringType?.FullName}::{mapped?.Name} (null={mapped is null})");
                }
                return mapped;
            }
            catch
            {
                if (CodeGenFlags.PrintDebug)
                {
                    PrintDebug(
                        $"[CodeGen:Method] TryMapToConstructedDeclaringType(dynamic) threw for {resolved.DeclaringType?.FullName}::{resolved.Name}");
                }
                return null;
            }
        }

        // Runtime generic types that still contain generic parameters (e.g. framework generic types
        // constructed with GenericTypeParameterBuilder arguments) can surface method signatures that
        // incorrectly use method-scoped generic slots. TypeBuilder.GetMethod can still project the
        // definition method onto the constructed runtime type in these cases.
        if (constructedDeclaringType.IsGenericType && constructedDeclaringType.ContainsGenericParameters)
        {
            try
            {
                var def = resolved;
                if (def.DeclaringType is not null &&
                    def.DeclaringType.IsGenericType &&
                    !def.DeclaringType.IsGenericTypeDefinition)
                {
                    var defType = def.DeclaringType.GetGenericTypeDefinition();
                    def = defType
                        .GetMethods(BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static)
                        .FirstOrDefault(m => MethodShapeEquals(m, resolved))
                        ?? def;
                }

                return TypeBuilder.GetMethod(constructedDeclaringType, def);
            }
            catch
            {
                return null;
            }
        }

        // For regular runtime constructed types, try to re-resolve directly.
        if (constructedDeclaringType.IsGenericType && !constructedDeclaringType.ContainsGenericParameters)
        {
            try
            {
                var flags = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static;
                var candidates = constructedDeclaringType.GetMethods(flags).Where(m => MethodShapeEquals(m, resolved));
                var mapped = candidates.FirstOrDefault();
                if (CodeGenFlags.PrintDebug)
                {
                    PrintDebug(
                        $"[CodeGen:Method] TryMapToConstructedDeclaringType(runtime-closed) {resolved.DeclaringType?.FullName}::{resolved.Name} -> " +
                        $"{mapped?.DeclaringType?.FullName}::{mapped?.Name} (null={mapped is null})");
                }
                return mapped;
            }
            catch
            {
                if (CodeGenFlags.PrintDebug)
                {
                    PrintDebug(
                        $"[CodeGen:Method] TryMapToConstructedDeclaringType(runtime-closed) threw for {resolved.DeclaringType?.FullName}::{resolved.Name}");
                }
                return null;
            }
        }

        return null;
    }

    private static MethodInfo? TryMapByGenericDefinitionSearch(Type? constructedDeclaringType, MethodInfo resolved)
    {
        if (constructedDeclaringType is null)
            return null;

        if (!constructedDeclaringType.IsGenericType)
            return null;

        Type defType;
        try
        {
            defType = constructedDeclaringType.IsGenericTypeDefinition
                ? constructedDeclaringType
                : constructedDeclaringType.GetGenericTypeDefinition();
        }
        catch
        {
            return null;
        }

        var flags = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static;

        MethodInfo? defMethod = null;
        foreach (var m in defType.GetMethods(flags))
        {
            if (MethodShapeEquals(m, resolved))
            {
                defMethod = m;
                break;
            }
        }

        if (defMethod is null)
            return null;

        // Map definition method onto constructed type.
        static bool IsDynamicAssembly(Type type)
        {
            try
            {
                return type.Assembly.IsDynamic;
            }
            catch (NotSupportedException)
            {
                return false;
            }
        }

        if (IsDynamicAssembly(constructedDeclaringType))
        {
            try { return TypeBuilder.GetMethod(constructedDeclaringType, defMethod); }
            catch { return null; }
        }

        try
        {
            // On normal runtime types, reflection should already return closed signatures, but try anyway.
            return constructedDeclaringType.GetMethods(flags).FirstOrDefault(m => MethodShapeEquals(m, resolved));
        }
        catch
        {
            return null;
        }
    }

    private static bool MethodShapeEquals(MethodInfo candidate, MethodInfo reference)
    {
        if (!string.Equals(candidate.Name, reference.Name, StringComparison.Ordinal))
            return false;

        if (candidate.IsStatic != reference.IsStatic)
            return false;

        // Treat "generic" as shape, regardless of whether we're looking at the definition or a constructed method.
        if (candidate.IsGenericMethod != reference.IsGenericMethod)
            return false;

        if (candidate.IsGenericMethod)
        {
            if (candidate.GetGenericArguments().Length != reference.GetGenericArguments().Length)
                return false;
        }

        var cp = candidate.GetParameters();
        var rp = reference.GetParameters();
        if (cp.Length != rp.Length)
            return false;

        for (var i = 0; i < cp.Length; i++)
        {
            // Compare ByRef-ness and Out-ness (this is what matters for the !0 bug)
            if (cp[i].ParameterType.IsByRef != rp[i].ParameterType.IsByRef)
                return false;

            if (cp[i].IsOut != rp[i].IsOut)
                return false;

            // If both are non-byref, also compare the raw parameter type name as a weak tie-breaker.
            if (!cp[i].ParameterType.IsByRef &&
                !string.Equals(cp[i].ParameterType.Name, rp[i].ParameterType.Name, StringComparison.Ordinal))
            {
                return false;
            }
        }

        return true;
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
                => codeGen.CacheRuntimeConstructor(constructorSymbol, ResolveWrappedConstructorInfo(wrapper, underlying, codeGen)),
            AliasSymbol aliasSymbol when aliasSymbol.UnderlyingSymbol is MethodSymbol underlying
                => codeGen.CacheRuntimeConstructor(constructorSymbol, GetClrConstructorInfo(underlying, codeGen)),
            SourceMethodSymbol sourceConstructor
                => codeGen.CacheRuntimeConstructor(constructorSymbol, (ConstructorInfo)codeGen.GetMemberBuilder(sourceConstructor)),
            SubstitutedMethodSymbol substitutedConstructor
                => codeGen.CacheRuntimeConstructor(constructorSymbol, SubstitutedMemberCodeGenResolver.GetConstructorInfo(substitutedConstructor, codeGen)),
            ConstructedMethodSymbol constructedConstructor
                => codeGen.CacheRuntimeConstructor(constructorSymbol, ResolveConstructedConstructorInfo(constructedConstructor, codeGen)),
            PEMethodSymbol peConstructor => codeGen.CacheRuntimeConstructor(constructorSymbol, ResolveRuntimeConstructorInfo(peConstructor, codeGen)),
            _ => throw new InvalidOperationException($"Unsupported constructor symbol type '{constructorSymbol.GetType()}'.")
        };

        resolved = EnsureClosedConstructedConstructorInfo(constructorSymbol, resolved, codeGen);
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

                        var owner = argument.DeclaringMethod is null ? "type" : "method";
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

            var directFromWrapper = TryResolveConstructorBySymbolSignature(wrapper, containingClrType, codeGen);
            if (directFromWrapper is not null)
            {
                if (CodeGenFlags.PrintDebug)
                    PrintDebug($"[CodeGen:Ctor] Wrapper signature match {wrapper} -> {directFromWrapper.DeclaringType?.FullName}::.ctor");
                return directFromWrapper;
            }
        }

        var resolvedUnderlying = GetClrConstructorInfo(underlying, codeGen);
        return EnsureClosedConstructedConstructorInfo(wrapper, resolvedUnderlying, codeGen);
    }

    private static MethodInfo? TryResolveMethodBySymbolSignature(
        MethodSymbol methodSymbol,
        Type constructedDeclaringType,
        CodeGenerator codeGen)
    {
        var flags = BindingFlags.Public | BindingFlags.NonPublic |
                    (methodSymbol.IsStatic ? BindingFlags.Static : BindingFlags.Instance);
        var searchType = constructedDeclaringType;
        var projectFromDefinition = false;

        if (constructedDeclaringType.IsGenericType && !constructedDeclaringType.IsGenericTypeDefinition)
        {
            try
            {
                searchType = constructedDeclaringType.GetGenericTypeDefinition();
                projectFromDefinition = true;
            }
            catch
            {
                searchType = constructedDeclaringType;
            }
        }

        try
        {
            foreach (var candidate in searchType.GetMethods(flags))
            {
                if (!RuntimeMethodMatchesSymbol(candidate, methodSymbol, codeGen))
                    continue;

                if (!projectFromDefinition)
                    return candidate;

                try
                {
                    return TypeBuilder.GetMethod(constructedDeclaringType, candidate);
                }
                catch
                {
                    return candidate;
                }
            }
        }
        catch
        {
        }

        return null;
    }

    private static ConstructorInfo? TryResolveConstructorBySymbolSignature(
        MethodSymbol constructorSymbol,
        Type constructedDeclaringType,
        CodeGenerator codeGen)
    {
        var flags = BindingFlags.Public | BindingFlags.NonPublic |
                    (constructorSymbol.IsStatic ? BindingFlags.Static : BindingFlags.Instance);
        var searchType = constructedDeclaringType;
        var projectFromDefinition = false;

        if (constructedDeclaringType.IsGenericType && !constructedDeclaringType.IsGenericTypeDefinition)
        {
            try
            {
                searchType = constructedDeclaringType.GetGenericTypeDefinition();
                projectFromDefinition = true;
            }
            catch
            {
                searchType = constructedDeclaringType;
            }
        }

        try
        {
            foreach (var candidate in searchType.GetConstructors(flags))
            {
                if (!RuntimeConstructorMatchesSymbol(candidate, constructorSymbol, codeGen))
                    continue;

                if (!projectFromDefinition)
                    return candidate;

                try
                {
                    return TypeBuilder.GetConstructor(constructedDeclaringType, candidate);
                }
                catch
                {
                    return candidate;
                }
            }
        }
        catch
        {
        }

        return null;
    }

    private static ConstructorInfo EnsureClosedConstructedConstructorInfo(
        MethodSymbol constructorSymbol,
        ConstructorInfo resolved,
        CodeGenerator codeGen)
    {
        if (!NeedsGenericClosureFix(resolved))
            return resolved;

        if (constructorSymbol.ContainingType is null)
            return resolved;

        Type targetDeclaringType;
        try
        {
            targetDeclaringType = codeGen.RuntimeSymbolResolver.GetType(constructorSymbol.ContainingType, treatUnitAsVoid: true, usage: RuntimeTypeUsage.MethodBody);
        }
        catch
        {
            return resolved;
        }

        if (resolved.DeclaringType == targetDeclaringType && !NeedsGenericClosureFix(resolved))
            return resolved;

        var definitionConstructor = resolved;
        if (definitionConstructor.DeclaringType is { IsGenericType: true, IsGenericTypeDefinition: false } resolvedDeclaringType)
        {
            var definitionType = resolvedDeclaringType.GetGenericTypeDefinition();
            definitionConstructor = definitionType
                .GetConstructors(BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static)
                .FirstOrDefault(candidate => ConstructorShapeEquals(candidate, resolved))
                ?? definitionConstructor;
        }

        try
        {
            if (targetDeclaringType.IsGenericType)
            {
                var projected = TypeBuilder.GetConstructor(targetDeclaringType, definitionConstructor);
                if (projected is not null)
                    return projected;
            }

            if (targetDeclaringType.GetType().FullName == "System.Reflection.Emit.TypeBuilderInstantiation" ||
                (targetDeclaringType.IsGenericType && targetDeclaringType.ContainsGenericParameters))
            {
                var mapped = TypeBuilder.GetConstructor(targetDeclaringType, definitionConstructor);
                if (mapped is not null)
                    return mapped;
            }
        }
        catch
        {
            // Fall through to direct resolution.
        }

        try
        {
            var runtimeParameterTypes = constructorSymbol.Parameters
                .Select(parameter => ResolveRuntimeConstructorParameterType(parameter, codeGen))
                .ToArray();

            var direct = targetDeclaringType.GetConstructor(
                BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic,
                binder: null,
                types: runtimeParameterTypes,
                modifiers: null);

            if (direct is not null)
                return direct;
        }
        catch (NotSupportedException)
        {
            // Reflection over TypeBuilderInstantiation can throw here.
        }
        catch (ArgumentException)
        {
            // Generic placeholder mismatch - try shape-based fallback.
        }

        try
        {
            var fallback = targetDeclaringType
                .GetConstructors(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)
                .FirstOrDefault(candidate => ConstructorShapeEquals(candidate, definitionConstructor));

            if (fallback is not null)
                return fallback;
        }
        catch
        {
            // Keep original constructor info as a last resort.
        }

        return resolved;
    }

    private static bool NeedsGenericClosureFix(ConstructorInfo constructor)
    {
        if (constructor.DeclaringType is { IsGenericType: true } declaringType)
        {
            foreach (var argument in declaringType.GetGenericArguments())
            {
                if (argument.IsGenericParameter && argument.DeclaringMethod is not null)
                    return true;
            }
        }

        foreach (var parameter in constructor.GetParameters())
        {
            if (HasInvalidGenericScopeInType(parameter.ParameterType, allowMethodGeneric: false))
                return true;
        }

        return false;
    }

    private static bool ConstructorShapeEquals(ConstructorInfo candidate, ConstructorInfo reference)
    {
        var candidateParameters = candidate.GetParameters();
        var referenceParameters = reference.GetParameters();
        if (candidateParameters.Length != referenceParameters.Length)
            return false;

        for (var i = 0; i < candidateParameters.Length; i++)
        {
            if (candidateParameters[i].ParameterType.IsByRef != referenceParameters[i].ParameterType.IsByRef)
                return false;

            if (candidateParameters[i].IsOut != referenceParameters[i].IsOut)
                return false;

            if (!candidateParameters[i].ParameterType.IsByRef &&
                !string.Equals(candidateParameters[i].ParameterType.Name, referenceParameters[i].ParameterType.Name, StringComparison.Ordinal))
            {
                return false;
            }
        }

        return true;
    }

    private static Type ResolveRuntimeConstructorParameterType(ParameterSymbol parameter, CodeGenerator codeGen)
    {
        var parameterType = parameter.Type;

        if (parameterType is TypeParameterSymbol typeParameter &&
            codeGen.TryResolveRuntimeTypeParameter(typeParameter, RuntimeTypeUsage.MethodBody, out var resolved))
        {
            return resolved;
        }

        if (parameter.IsByRefParameter)
        {
            var byRefElementType = parameter.GetByRefElementType();
            if (byRefElementType is TypeParameterSymbol byRefTypeParameter &&
                codeGen.TryResolveRuntimeTypeParameter(byRefTypeParameter, RuntimeTypeUsage.MethodBody, out var resolvedByRef))
            {
                return resolvedByRef.MakeByRefType();
            }
        }

        return TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(parameterType, codeGen);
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

    private static MethodInfo ResolveRuntimeMethodInfo(PEMethodSymbol methodSymbol, CodeGenerator codeGen)
    {
        var runtimeType = GetContainingRuntimeType(methodSymbol, codeGen);
        var bindingFlags = GetBindingFlags(methodSymbol);

        foreach (var candidate in GetCandidateRuntimeMethods(runtimeType, methodSymbol, bindingFlags))
        {
            if (!RuntimeMethodMatchesSymbol(candidate, methodSymbol, codeGen))
                continue;

            return candidate;
        }

        if (TryResolveConstructedGenericDefinitionMethod(runtimeType, methodSymbol, bindingFlags, codeGen) is { } constructedMethod)
            return constructedMethod;

        throw new InvalidOperationException($"Unable to resolve runtime MethodInfo for '{methodSymbol}' on '{runtimeType}'.");
    }

    private static MethodInfo? TryResolveConstructedGenericDefinitionMethod(
        Type runtimeType,
        PEMethodSymbol methodSymbol,
        BindingFlags bindingFlags,
        CodeGenerator codeGen)
    {
        if (!runtimeType.IsGenericTypeDefinition)
            return null;

        foreach (var candidate in GetCandidateRuntimeMethods(runtimeType, methodSymbol, bindingFlags))
        {
            if (!CanInferConstructedDeclaringType(candidate, methodSymbol))
                continue;

            var genericParameters = runtimeType.GetGenericArguments();
            var inferredArguments = new Type?[genericParameters.Length];

            var runtimeParameters = candidate.GetParameters();
            for (var i = 0; i < runtimeParameters.Length; i++)
                InferDeclaringTypeArguments(runtimeParameters[i].ParameterType, methodSymbol.Parameters[i].Type, inferredArguments, codeGen);

            InferDeclaringTypeArguments(candidate.ReturnType, methodSymbol.ReturnType, inferredArguments, codeGen);

            if (inferredArguments.Any(static argument => argument is null))
                continue;

            var constructedType = runtimeType.MakeGenericType(inferredArguments!);
            foreach (var constructedCandidate in GetCandidateRuntimeMethods(constructedType, methodSymbol, bindingFlags))
            {
                if (constructedCandidate.MetadataToken == candidate.MetadataToken &&
                    Equals(constructedCandidate.Module.ModuleVersionId, candidate.Module.ModuleVersionId))
                {
                    return constructedCandidate;
                }
            }
        }

        return null;
    }

    private static bool CanInferConstructedDeclaringType(MethodInfo candidate, PEMethodSymbol methodSymbol)
    {
        if (!string.Equals(candidate.Name, methodSymbol.MetadataName, StringComparison.Ordinal))
            return false;

        if (candidate.IsStatic != methodSymbol.IsStatic)
            return false;

        if (candidate.IsGenericMethod != methodSymbol.IsGenericMethod)
            return false;

        if (candidate.IsGenericMethod && candidate.GetGenericArguments().Length != methodSymbol.TypeParameters.Length)
            return false;

        return candidate.GetParameters().Length == methodSymbol.Parameters.Length;
    }

    private static void InferDeclaringTypeArguments(
        Type runtimeType,
        TypeSymbol symbolType,
        Type?[] inferredArguments,
        CodeGenerator codeGen)
    {
        if (runtimeType.IsByRef)
        {
            InferDeclaringTypeArguments(runtimeType.GetElementType()!, symbolType.GetNonNullableType(), inferredArguments, codeGen);
            return;
        }

        if (runtimeType.IsArray)
        {
            var symbolElementType = symbolType is ArrayTypeSymbol arrayType
                ? arrayType.ElementType
                : symbolType;
            InferDeclaringTypeArguments(runtimeType.GetElementType()!, symbolElementType, inferredArguments, codeGen);
            return;
        }

        if (runtimeType.IsGenericParameter)
        {
            if (runtimeType.DeclaringMethod is not null)
                return;

            var ordinal = runtimeType.GenericParameterPosition;
            if ((uint)ordinal >= (uint)inferredArguments.Length)
                return;

            inferredArguments[ordinal] ??= TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(symbolType, codeGen);
            return;
        }

        if (!runtimeType.IsGenericType)
            return;

        var runtimeArguments = runtimeType.GetGenericArguments();
        if (symbolType is not NamedTypeSymbol symbolNamed ||
            symbolNamed.TypeArguments.Length != runtimeArguments.Length)
        {
            return;
        }

        for (var i = 0; i < runtimeArguments.Length; i++)
            InferDeclaringTypeArguments(runtimeArguments[i], symbolNamed.TypeArguments[i], inferredArguments, codeGen);
    }

    private static IEnumerable<MethodInfo> GetCandidateRuntimeMethods(Type runtimeType, PEMethodSymbol methodSymbol, BindingFlags bindingFlags)
    {
        var metadataName = methodSymbol.MetadataName;

        var directMatches = runtimeType.GetMember(metadataName, MemberTypes.Method, bindingFlags)
            .OfType<MethodInfo>()
            .ToArray();

        if (directMatches.Length > 0)
            return directMatches;

        return runtimeType.GetMethods(bindingFlags)
            .Where(m => string.Equals(m.Name, metadataName, StringComparison.Ordinal));
    }

    private static ConstructorInfo ResolveRuntimeConstructorInfo(PEMethodSymbol constructorSymbol, CodeGenerator codeGen)
    {
        if (!constructorSymbol.IsConstructor && constructorSymbol.MethodKind != MethodKind.StaticConstructor)
            throw new InvalidOperationException($"Symbol '{constructorSymbol}' is not a constructor.");

        var runtimeType = GetContainingRuntimeType(constructorSymbol, codeGen);
        var bindingFlags = GetBindingFlags(constructorSymbol);

        foreach (var candidate in runtimeType.GetConstructors(bindingFlags))
        {
            if (!RuntimeConstructorMatchesSymbol(candidate, constructorSymbol, codeGen))
                continue;

            return candidate;
        }

        throw new InvalidOperationException($"Unable to resolve runtime ConstructorInfo for '{constructorSymbol}' on '{runtimeType}'.");
    }

    private static Type GetContainingRuntimeType(PEMethodSymbol methodSymbol, CodeGenerator codeGen)
    {
        if (methodSymbol.ContainingType is null)
            throw new InvalidOperationException($"Method symbol '{methodSymbol}' is missing a containing type.");

        return TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(methodSymbol.ContainingType, codeGen);
    }

    private static BindingFlags GetBindingFlags(MethodSymbol methodSymbol)
    {
        var flags = BindingFlags.Public | BindingFlags.NonPublic;
        flags |= methodSymbol.IsStatic ? BindingFlags.Static : BindingFlags.Instance;
        flags |= BindingFlags.DeclaredOnly;
        return flags;
    }

    private static bool RuntimeMethodMatchesSymbol(MethodInfo candidate, PEMethodSymbol methodSymbol, CodeGenerator codeGen)
    {
        if (!string.Equals(candidate.Name, methodSymbol.MetadataName, StringComparison.Ordinal))
            return false;

        if (!RuntimeTypeMatches(candidate.DeclaringType, methodSymbol.ContainingType, codeGen))
            return false;

        if (candidate.IsStatic != methodSymbol.IsStatic)
            return false;

        if (candidate.IsGenericMethod != methodSymbol.IsGenericMethod)
            return false;

        if (candidate.IsGenericMethod && candidate.GetGenericArguments().Length != methodSymbol.TypeParameters.Length)
            return false;

        if (methodSymbol.ReflectionMethodBase is MethodInfo metadataMethod &&
            !RuntimeMethodMatchesMetadataSignature(candidate, metadataMethod))
        {
            return false;
        }
        else if (methodSymbol.ReflectionMethodBase is MethodInfo)
        {
            // For PE methods from constructed generic containers, the symbol parameters
            // can be substituted (for example Control) while the runtime MethodInfo is
            // still declared on the generic definition (for example T). Matching the
            // ref/lib metadata signature identifies the runtime method; further
            // symbol-parameter comparison would reject valid generic-definition members.
            return true;
        }

        if (!ParametersMatch(candidate.GetParameters(), methodSymbol.Parameters, codeGen))
            return false;

        return ReturnTypesMatch(candidate.ReturnType, methodSymbol.ReturnType, codeGen);
    }

    private static bool RuntimeMethodMatchesSymbol(MethodInfo candidate, MethodSymbol methodSymbol, CodeGenerator codeGen)
    {
        if (methodSymbol is PEMethodSymbol peMethodSymbol)
            return RuntimeMethodMatchesSymbol(candidate, peMethodSymbol, codeGen);

        if (!string.Equals(candidate.Name, methodSymbol.MetadataName, StringComparison.Ordinal))
            return false;

        if (!RuntimeTypeMatches(candidate.DeclaringType, methodSymbol.ContainingType, codeGen))
            return false;

        if (candidate.IsStatic != methodSymbol.IsStatic)
            return false;

        if (candidate.IsGenericMethod != methodSymbol.IsGenericMethod)
            return false;

        if (candidate.IsGenericMethod && candidate.GetGenericArguments().Length != methodSymbol.TypeParameters.Length)
            return false;

        if (!ParametersMatch(candidate.GetParameters(), methodSymbol.Parameters, codeGen))
            return false;

        return ReturnTypesMatch(candidate.ReturnType, methodSymbol.ReturnType, codeGen);
    }

    private static bool RuntimeMethodMatchesMetadataSignature(MethodInfo runtimeMethod, MethodInfo metadataMethod)
    {
        if (!string.Equals(runtimeMethod.Name, metadataMethod.Name, StringComparison.Ordinal))
            return false;

        if (runtimeMethod.IsStatic != metadataMethod.IsStatic)
            return false;

        if (runtimeMethod.IsGenericMethod != metadataMethod.IsGenericMethod)
            return false;

        if (runtimeMethod.IsGenericMethod &&
            runtimeMethod.GetGenericArguments().Length != metadataMethod.GetGenericArguments().Length)
        {
            return false;
        }

        var runtimeParameters = runtimeMethod.GetParameters();
        var metadataParameters = metadataMethod.GetParameters();
        if (runtimeParameters.Length != metadataParameters.Length)
            return false;

        for (var i = 0; i < runtimeParameters.Length; i++)
        {
            if (!RuntimeTypeMatchesMetadataType(runtimeParameters[i].ParameterType, metadataParameters[i].ParameterType))
                return false;
        }

        return RuntimeTypeMatchesMetadataType(runtimeMethod.ReturnType, metadataMethod.ReturnType);
    }

    private static bool RuntimeTypeMatchesMetadataType(Type runtimeType, Type metadataType)
    {
        if (runtimeType.IsByRef || metadataType.IsByRef)
        {
            if (runtimeType.IsByRef != metadataType.IsByRef)
                return false;

            return RuntimeTypeMatchesMetadataType(runtimeType.GetElementType()!, metadataType.GetElementType()!);
        }

        if (runtimeType.IsPointer || metadataType.IsPointer)
        {
            if (runtimeType.IsPointer != metadataType.IsPointer)
                return false;

            return RuntimeTypeMatchesMetadataType(runtimeType.GetElementType()!, metadataType.GetElementType()!);
        }

        if (runtimeType.IsArray || metadataType.IsArray)
        {
            if (runtimeType.IsArray != metadataType.IsArray)
                return false;

            if (runtimeType.GetArrayRank() != metadataType.GetArrayRank())
                return false;

            return RuntimeTypeMatchesMetadataType(runtimeType.GetElementType()!, metadataType.GetElementType()!);
        }

        if (runtimeType.IsGenericParameter || metadataType.IsGenericParameter)
        {
            if (runtimeType.IsGenericParameter != metadataType.IsGenericParameter)
                return false;

            if (runtimeType.GenericParameterPosition != metadataType.GenericParameterPosition)
                return false;

            return (runtimeType.DeclaringMethod is not null) == (metadataType.DeclaringMethod is not null);
        }

        if (runtimeType.IsGenericType || metadataType.IsGenericType)
        {
            if (runtimeType.IsGenericType != metadataType.IsGenericType)
                return false;

            var runtimeDefinition = runtimeType.IsGenericTypeDefinition
                ? runtimeType
                : runtimeType.GetGenericTypeDefinition();
            var metadataDefinition = metadataType.IsGenericTypeDefinition
                ? metadataType
                : metadataType.GetGenericTypeDefinition();

            if (!MetadataTypeIdentityEquals(runtimeDefinition, metadataDefinition))
                return false;

            var runtimeArgs = runtimeType.GetGenericArguments();
            var metadataArgs = metadataType.GetGenericArguments();
            if (runtimeArgs.Length != metadataArgs.Length)
                return false;

            for (var i = 0; i < runtimeArgs.Length; i++)
            {
                if (!RuntimeTypeMatchesMetadataType(runtimeArgs[i], metadataArgs[i]))
                    return false;
            }

            return true;
        }

        return MetadataTypeIdentityEquals(runtimeType, metadataType);
    }

    private static bool MetadataTypeIdentityEquals(Type runtimeType, Type metadataType)
    {
        if (runtimeType == metadataType)
            return true;

        if (string.Equals(runtimeType.FullName, metadataType.FullName, StringComparison.Ordinal))
            return true;

        return string.Equals(runtimeType.Name, metadataType.Name, StringComparison.Ordinal)
               && string.Equals(runtimeType.Namespace, metadataType.Namespace, StringComparison.Ordinal);
    }

    private static bool RuntimeConstructorMatchesSymbol(ConstructorInfo candidate, PEMethodSymbol constructorSymbol, CodeGenerator codeGen)
    {
        if (!string.Equals(candidate.Name, constructorSymbol.MetadataName, StringComparison.Ordinal))
            return false;

        if (!RuntimeTypeMatches(candidate.DeclaringType, constructorSymbol.ContainingType, codeGen))
            return false;

        if (candidate.IsStatic != constructorSymbol.IsStatic)
            return false;

        return ParametersMatch(candidate.GetParameters(), constructorSymbol.Parameters, codeGen);
    }

    private static bool RuntimeConstructorMatchesSymbol(ConstructorInfo candidate, MethodSymbol constructorSymbol, CodeGenerator codeGen)
    {
        if (constructorSymbol is PEMethodSymbol peMethodSymbol)
            return RuntimeConstructorMatchesSymbol(candidate, peMethodSymbol, codeGen);

        if (!string.Equals(candidate.Name, constructorSymbol.MetadataName, StringComparison.Ordinal))
            return false;

        if (!RuntimeTypeMatches(candidate.DeclaringType, constructorSymbol.ContainingType, codeGen))
            return false;

        if (candidate.IsStatic != constructorSymbol.IsStatic)
            return false;

        return ParametersMatch(candidate.GetParameters(), constructorSymbol.Parameters, codeGen);
    }

    internal static ConstructorInfo? TryResolveConstructorBySymbolSignatureForType(
        MethodSymbol constructorSymbol,
        Type constructedDeclaringType,
        CodeGenerator codeGen)
        => TryResolveConstructorBySymbolSignature(constructorSymbol, constructedDeclaringType, codeGen);

    private static bool RuntimeTypeMatches(Type? runtimeType, TypeSymbol? symbolType, CodeGenerator codeGen)
    {
        if (runtimeType is null || symbolType is null)
            return false;

        var expected = TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(symbolType, codeGen);

        if (runtimeType == expected)
            return true;

        if (runtimeType.IsGenericTypeDefinition && expected.IsGenericType)
            return runtimeType == expected.GetGenericTypeDefinition();

        if (runtimeType.IsGenericType && expected.IsGenericTypeDefinition)
            return runtimeType.GetGenericTypeDefinition() == expected;

        return false;
    }

    internal static bool ParametersMatch(ParameterInfo[] runtimeParameters, ImmutableArray<ParameterSymbol> parameterSymbols, CodeGenerator codeGen)
    {
        if (runtimeParameters.Length != parameterSymbols.Length)
            return false;

        for (var i = 0; i < runtimeParameters.Length; i++)
        {
            if (!ParameterMatches(runtimeParameters[i], parameterSymbols[i], codeGen))
                return false;
        }

        return true;
    }

    private static bool ParameterMatches(ParameterInfo runtimeParameter, ParameterSymbol symbolParameter, CodeGenerator codeGen)
    {
        if (symbolParameter.RefKind == RefKind.Out && !runtimeParameter.IsOut)
            return false;

        if (symbolParameter.RefKind == RefKind.Ref && !runtimeParameter.ParameterType.IsByRef)
            return false;

        if (symbolParameter.RefKind == RefKind.In && !(runtimeParameter.IsIn || runtimeParameter.ParameterType.IsByRef))
            return false;

        var runtimeParameterType = runtimeParameter.ParameterType;
        var symbolParameterType = symbolParameter.Type;

        if (symbolParameter.IsByRefParameter)
        {
            if (!runtimeParameterType.IsByRef)
                return false;

            runtimeParameterType = runtimeParameterType.GetElementType() ?? runtimeParameterType;
            symbolParameterType = symbolParameter.GetByRefElementType();
        }

        return TypesEquivalent(runtimeParameterType, symbolParameterType, codeGen);
    }

    internal static bool ReturnTypesMatch(Type runtimeReturnType, TypeSymbol symbolReturnType, CodeGenerator codeGen)
    {
        if (symbolReturnType.SpecialType == SpecialType.System_Void)
            return runtimeReturnType == typeof(void);

        if (symbolReturnType.SpecialType == SpecialType.System_Unit)
        {
            if (runtimeReturnType == typeof(void))
                return true;

            if (codeGen.UnitType is not null)
                return TypesEquivalentCore(runtimeReturnType, codeGen.UnitType);

            return false;
        }

        return TypesEquivalent(runtimeReturnType, symbolReturnType, codeGen);
    }

    internal static bool TypesEquivalent(Type runtimeType, TypeSymbol symbolType, CodeGenerator codeGen)
    {
        if (symbolType is TypeParameterSymbol typeParameter)
            return RuntimeTypeMatchesTypeParameter(runtimeType, typeParameter);

        if (symbolType.SpecialType == SpecialType.System_Unit)
        {
            if (runtimeType == typeof(void))
                return true;

            if (codeGen.UnitType is not null)
                return TypesEquivalentCore(runtimeType, codeGen.UnitType);

            return false;
        }

        if (symbolType is NamedTypeSymbol namedTuple && !namedTuple.TupleElements.IsDefaultOrEmpty && namedTuple.TupleElements.Length > 0)
            return RuntimeTupleMatchesSymbol(runtimeType, namedTuple.TupleElements, codeGen);

        var expectedType = TypeSymbolExtensionsForCodeGen.GetClrType(symbolType, codeGen);
        return TypesEquivalentCore(runtimeType, expectedType);
    }

    private static bool RuntimeTypeMatchesTypeParameter(Type runtimeType, TypeParameterSymbol typeParameter)
    {
        if (!runtimeType.IsGenericParameter)
            return false;

        // Persisted generic parameter builders expose their slot kind before
        // DeclaringMethod is available. Use that kind when matching signatures.
        bool isMethodParameter = typeParameter.OwnerKind == TypeParameterOwnerKind.Method;
        if (isMethodParameter != runtimeType.IsGenericMethodParameter)
            return false;

        if (runtimeType.GenericParameterPosition != typeParameter.Ordinal)
            return false;

        return string.Equals(runtimeType.Name, typeParameter.Name, StringComparison.Ordinal);
    }

    private static ConstructorInfo ResolveConstructedConstructorInfo(ConstructedMethodSymbol constructedConstructor, CodeGenerator codeGen)
    {
        if (constructedConstructor is null)
            throw new ArgumentNullException(nameof(constructedConstructor));

        if (constructedConstructor.Definition is SourceMethodSymbol sourceDefinition &&
            codeGen.TryGetMemberBuilder(sourceDefinition, constructedConstructor.TypeArguments, out var cachedMember) &&
            cachedMember is ConstructorInfo cachedConstructor)
        {
            return cachedConstructor;
        }

        var definitionInfo = GetClrConstructorInfo(constructedConstructor.Definition, codeGen);
        var declaringType = definitionInfo.DeclaringType;

        if (declaringType is null)
            return definitionInfo;

        if (constructedConstructor.TypeArguments.IsDefaultOrEmpty || constructedConstructor.TypeArguments.Length == 0)
            return definitionInfo;

        if (!declaringType.IsGenericTypeDefinition && !declaringType.ContainsGenericParameters)
            return definitionInfo;

        var runtimeArguments = constructedConstructor.TypeArguments
            .Select(arg => TypeSymbolExtensionsForCodeGen.GetClrType(arg, codeGen))
            .ToArray();

        var constructedRuntimeType = declaringType.IsGenericTypeDefinition
            ? declaringType.MakeGenericType(runtimeArguments)
            : declaringType;

        if (constructedRuntimeType is TypeBuilder typeBuilder)
        {
            var constructed = TypeBuilder.GetConstructor(typeBuilder, definitionInfo)
                ?? throw new InvalidOperationException($"Unable to map constructed constructor '{constructedConstructor}' to runtime info.");

            if (constructedConstructor.Definition is SourceMethodSymbol sourceConstructor)
                codeGen.AddMemberBuilder(sourceConstructor, constructed, constructedConstructor.TypeArguments);

            return constructed;
        }

        var parameterTypes = constructedConstructor.Parameters
            .Select(p => TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(p.Type, codeGen))
            .ToArray();

        var resolved = constructedRuntimeType.GetConstructor(
            BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic,
            binder: null,
            types: parameterTypes,
            modifiers: null);

        if (resolved is not null)
        {
            if (constructedConstructor.Definition is SourceMethodSymbol sourceConstructor)
                codeGen.AddMemberBuilder(sourceConstructor, resolved, constructedConstructor.TypeArguments);
            return resolved;
        }

        return definitionInfo;
    }

    private static bool TypesEquivalentCore(Type left, Type right)
    {
        if (left == right)
            return true;

        if (left.IsByRef || right.IsByRef)
        {
            if (left.IsByRef != right.IsByRef)
                return false;

            return TypesEquivalentCore(left.GetElementType()!, right.GetElementType()!);
        }

        if (left.IsPointer || right.IsPointer)
        {
            if (left.IsPointer != right.IsPointer)
                return false;

            return TypesEquivalentCore(left.GetElementType()!, right.GetElementType()!);
        }

        if (left.IsArray || right.IsArray)
        {
            if (left.IsArray != right.IsArray)
                return false;

            if (left.GetArrayRank() != right.GetArrayRank())
                return false;

            return TypesEquivalentCore(left.GetElementType()!, right.GetElementType()!);
        }

        if (left.IsGenericType || right.IsGenericType)
        {
            if (left.IsGenericType != right.IsGenericType)
                return false;

            if (left.IsGenericTypeDefinition != right.IsGenericTypeDefinition)
            {
                if (left.IsGenericTypeDefinition)
                    left = left.MakeGenericType(right.GetGenericArguments());
                else if (right.IsGenericTypeDefinition)
                    right = right.MakeGenericType(left.GetGenericArguments());
            }

            if (left.GetGenericTypeDefinition() != right.GetGenericTypeDefinition())
                return false;

            var leftArgs = left.GetGenericArguments();
            var rightArgs = right.GetGenericArguments();

            if (leftArgs.Length != rightArgs.Length)
                return false;

            for (var i = 0; i < leftArgs.Length; i++)
            {
                if (!TypesEquivalentCore(leftArgs[i], rightArgs[i]))
                    return false;
            }

            return true;
        }

        return left == right;
    }

    private static bool RuntimeTupleMatchesSymbol(Type runtimeType, ImmutableArray<FieldSymbol> tupleElements, CodeGenerator codeGen)
    {
        var runtimeElementTypes = FlattenValueTupleElementTypes(runtimeType);
        if (runtimeElementTypes is null)
            return false;

        if (runtimeElementTypes.Length != tupleElements.Length)
            return false;

        for (var i = 0; i < runtimeElementTypes.Length; i++)
        {
            if (!TypesEquivalent(runtimeElementTypes[i], tupleElements[i].Type, codeGen))
                return false;
        }

        return true;
    }

    private static Type[]? FlattenValueTupleElementTypes(Type runtimeType)
    {
        if (!IsValueTupleType(runtimeType))
            return null;

        if (!runtimeType.IsGenericType)
            return Array.Empty<Type>();

        var genericArguments = runtimeType.GetGenericArguments();

        if (genericArguments.Length <= 7)
            return genericArguments;

        if (genericArguments.Length != 8)
            return null;

        var nested = FlattenValueTupleElementTypes(genericArguments[7]);
        if (nested is null)
            return null;

        var result = new Type[7 + nested.Length];
        Array.Copy(genericArguments, result, 7);
        Array.Copy(nested, 0, result, 7, nested.Length);
        return result;
    }

    private static bool IsValueTupleType(Type runtimeType)
    {
        var definition = runtimeType;
        if (runtimeType.IsGenericType)
            definition = runtimeType.GetGenericTypeDefinition();

        var fullName = definition.FullName ?? definition.Name;
        return fullName == "System.ValueTuple" || fullName.StartsWith("System.ValueTuple`", StringComparison.Ordinal);
    }
}
