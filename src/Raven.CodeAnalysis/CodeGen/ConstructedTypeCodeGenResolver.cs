using System;
using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// Reflection construction belongs to the .NET backend. Semantic symbols supply
// definitions and substitutions; runtime parameter caches belong to this emit.
internal static class ConstructedTypeCodeGenResolver
{
    internal static System.Reflection.TypeInfo GetTypeInfo(ConstructedNamedTypeSymbol symbol, CodeGenerator codeGen)
    {
        if (symbol.ConstructedFrom is PENamedTypeSymbol imported)
        {
            var definition = TypeSymbolExtensionsForCodeGen.GetClrType(imported, codeGen);
            var arguments = TypeSymbolExtensionsForCodeGen.GetRuntimeTypeArguments(symbol, definition);
            if (arguments.IsDefaultOrEmpty)
                return definition.GetTypeInfo();

            return definition.MakeGenericType(ResolveArguments(symbol, arguments, codeGen)).GetTypeInfo();
        }

        if (symbol.ConstructedFrom is not SourceNamedTypeSymbol source)
            throw new InvalidOperationException("ConstructedNamedTypeSymbol is not based on a supported symbol type.");

        var builder = codeGen.GetTypeBuilder(source) ??
            throw new InvalidOperationException("Missing type builder for generic definition.");
        if (source.IsExtensionDeclaration)
            return builder.GetTypeInfo();

        // Hoisted cases may have fewer parameters than their lexical owner.
        var runtimeArguments = TypeSymbolExtensionsForCodeGen.GetRuntimeTypeArguments(symbol, builder);
        if (runtimeArguments.IsDefaultOrEmpty)
            return builder.GetTypeInfo();

        var resolved = ResolveArguments(symbol, runtimeArguments, codeGen);
        try
        {
            return builder.MakeGenericType(resolved).GetTypeInfo();
        }
        catch (InvalidOperationException exception)
        {
            throw new InvalidOperationException(
                $"Unable to construct runtime type '{source.ToFullyQualifiedMetadataName()}' " +
                $"from builder '{builder}' with {resolved.Length} type argument(s).",
                exception);
        }
    }

    private static Type[] ResolveArguments(ConstructedNamedTypeSymbol symbol, ImmutableArray<TypeSymbol> arguments, CodeGenerator codeGen)
    {
        var resolved = new Type[arguments.Length];
        for (var index = 0; index < arguments.Length; index++)
            resolved[index] = ResolveRuntimeTypeArgument(symbol, arguments[index], codeGen);

        return resolved;
    }

    private static Type ResolveRuntimeTypeArgument(ConstructedNamedTypeSymbol symbol, TypeSymbol typeArgument, CodeGenerator codeGen)
    {
        if (typeArgument is not TypeParameterSymbol parameter)
            return TypeSymbolExtensionsForCodeGen.GetClrType(typeArgument, codeGen);

        if (codeGen.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out var bodyType))
            return bodyType;

        if (parameter.OwnerKind == TypeParameterOwnerKind.Method &&
            parameter.DeclaringMethodParameterOwner is MethodSymbol method)
        {
            var ordinal = parameter.Ordinal;
            if (GetMethodParameter(method, ordinal, codeGen) is Type direct)
                return direct;

            codeGen.TryGetRuntimeTypeForTypeParameter(parameter, out var signature);
            if (signature is not null)
            {
                if (IsMethodGenericParameter(signature))
                    return signature;

                if (GetMethodParameter(method, ordinal, codeGen) is Type refreshed)
                    return codeGen.CacheRuntimeTypeParameter(parameter, refreshed);
            }

            if (symbol.ConstructedFrom is SynthesizedAsyncStateMachineTypeSymbol machine &&
                GetMethodParameter(machine.AsyncMethod, ordinal, codeGen) is Type mapped)
                return codeGen.CacheRuntimeTypeParameter(parameter, mapped);

            if (signature is not null)
                return signature;
        }
        else if (codeGen.TryGetRuntimeTypeForTypeParameter(parameter, out var runtimeType))
        {
            return runtimeType;
        }

        var owner = parameter.ContainingType;
        if (owner is SynthesizedAsyncStateMachineTypeSymbol directOwner &&
            directOwner.TryMapToAsyncMethodTypeParameter(parameter, out var asyncParameter))
            return ResolveAsyncParameter(directOwner, asyncParameter, codeGen);

        if (owner is ConstructedNamedTypeSymbol constructed &&
            constructed.ConstructedFrom is SynthesizedAsyncStateMachineTypeSymbol constructedOwner &&
            parameter.OriginalDefinition is TypeParameterSymbol original &&
            constructedOwner.TryMapToAsyncMethodTypeParameter(original, out var mappedParameter))
            return ResolveAsyncParameter(constructedOwner, mappedParameter, codeGen);

        throw new InvalidOperationException("Unable to map state machine type parameter to async method generic parameter.");
    }

    private static Type ResolveAsyncParameter(SynthesizedAsyncStateMachineTypeSymbol machine, TypeParameterSymbol parameter, CodeGenerator codeGen)
    {
        var method = machine.AsyncMethod;
        var ordinal = parameter.Ordinal;
        if (GetMethodParameter(method, ordinal, codeGen) is Type direct)
            return codeGen.CacheRuntimeTypeParameter(parameter, direct);

        codeGen.TryGetRuntimeTypeForTypeParameter(parameter, out var signature);
        if (signature is not null && IsMethodGenericParameter(signature))
            return signature;

        if (GetMethodParameter(method, ordinal, codeGen) is Type refreshed)
            return codeGen.CacheRuntimeTypeParameter(parameter, refreshed);

        if (signature is not null)
            throw new InvalidOperationException("Unable to map async method type parameter to runtime generic parameter.");

        throw new InvalidOperationException("Unable to resolve async method generic parameter for state machine mapping.");
    }

    private static Type? GetMethodParameter(MethodSymbol method, int ordinal, CodeGenerator codeGen)
    {
        ArgumentNullException.ThrowIfNull(method);
        if (GetSourceMethod(method) is SourceMethodSymbol source &&
            codeGen.TryGetMemberBuilder(source, out var member) &&
            member is MethodInfo info)
        {
            var definition = info.IsGenericMethodDefinition ? info : info.GetGenericMethodDefinition();
            var arguments = definition.GetGenericArguments();
            if (ordinal >= 0 && ordinal < arguments.Length)
                return arguments[ordinal];
        }

        return null;
    }

    private static bool IsMethodGenericParameter(Type runtimeType)
    {
        try
        {
            return runtimeType.IsGenericParameter && runtimeType.IsGenericMethodParameter;
        }
        catch (NotSupportedException)
        {
            return false;
        }
    }

    private static SourceMethodSymbol? GetSourceMethod(MethodSymbol method)
    {
        if (method is SourceMethodSymbol source)
            return source;

        if (method is AliasSymbol alias && alias.UnderlyingSymbol is MethodSymbol aliasMethod &&
            GetSourceMethod(aliasMethod) is SourceMethodSymbol aliasSource)
            return aliasSource;

        if (method.UnderlyingSymbol is MethodSymbol underlying && !ReferenceEquals(underlying, method) &&
            GetSourceMethod(underlying) is SourceMethodSymbol underlyingSource)
            return underlyingSource;

        var original = method.OriginalDefinition;
        if (original is not null && !ReferenceEquals(original, method) &&
            GetSourceMethod(original) is SourceMethodSymbol originalSource)
            return originalSource;

        var definition = method.ConstructedFrom;
        if (definition is not null && !ReferenceEquals(definition, method))
            return GetSourceMethod(definition);

        return null;
    }
}
