using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// Resolves generic method constructions for the .NET backend. Semantic symbols
// provide substitutions; all runtime mappings and caches belong to this emission.
internal static class ConstructedMethodCodeGenResolver
{
    internal static MethodInfo GetMethodInfo(ConstructedMethodSymbol construction, CodeGenerator codeGen)
    {
        if (codeGen is null)
            throw new ArgumentNullException(nameof(codeGen));

        var containingType = construction.ContainingType
            ?? throw new InvalidOperationException("Constructed method is missing a containing type.");

        var containingClrType = TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(containingType, codeGen);
        var isTypeBuilderInstantiation = string.Equals(
            containingClrType.GetType().FullName,
            "System.Reflection.Emit.TypeBuilderInstantiation",
            StringComparison.Ordinal);
        var methodSearchType = isTypeBuilderInstantiation
            ? containingClrType.GetGenericTypeDefinition()
            : containingClrType;
        var parameterSymbols = construction.Parameters;
        var returnTypeSymbol = construction.ReturnType;
        var debug = ConstructedMethodDebugging.IsEnabled();
        var runtimeTypeArguments = ConstructedMethodProjection.Arguments(construction, codeGen);

        // A constructed owner can wrap the source method in a substituted symbol.
        // Resolve its builder from the declaration before mapping it onto that owner.
        if (methodSearchType is TypeBuilder && construction.OriginalDefinition is SourceMethodSymbol sourceMethod)
        {
            if (codeGen.GetMemberBuilder(sourceMethod) is not MethodBuilder methodBuilder)
                throw new InvalidOperationException($"Method builder for '{sourceMethod.Name}' is unavailable.");

            MethodInfo method = methodBuilder;
            // Calls on generic owners need a MemberRef on the constructed owner,
            // including an open construction using the caller's type parameters.
            if (containingClrType.IsGenericType)
            {
                var owner = containingClrType.IsGenericTypeDefinition
                    ? containingClrType.MakeGenericType(containingClrType.GetGenericArguments())
                    : containingClrType;
                method = TypeBuilder.GetMethod(owner, methodBuilder);
            }
            return method.IsGenericMethodDefinition
                ? method.MakeGenericMethod(runtimeTypeArguments)
                : method;
        }

        if (debug)
        {
            static string FormatType(Type type)
            {
                if (type is null)
                    return "<null>";

                var owner = "n/a";
                if (type.IsGenericParameter)
                {
                    try
                    {
                        owner = type.DeclaringMethod is null ? "type" : "method";
                    }
                    catch (NotSupportedException)
                    {
                        owner = "signature";
                    }
                }
                var position = type.IsGenericParameter ? type.GenericParameterPosition : -1;
                var formatted = $"{type} (gp={type.IsGenericParameter}, owner={owner}, pos={position})";

                if (!type.IsGenericType)
                    return formatted;

                var args = type.GetGenericArguments();
                var formattedArgs = string.Join(", ", args.Select(FormatType));
                return $"{formatted}[{formattedArgs}]";
            }

            for (var i = 0; i < construction.TypeArguments.Length && i < runtimeTypeArguments.Length; i++)
            {
                var runtimeArg = runtimeTypeArguments[i];
                var symbolArg = construction.TypeArguments[i];
                var symbolDescription = symbolArg is NamedTypeSymbol named
                    ? $"{named.ConstructedFrom}<{string.Join(", ", named.TypeArguments.Select(a => $"{a} (kind={a.TypeKind})"))}>"
                    : symbolArg.ToString();
                Console.Error.WriteLine($"[ConstructedMethodSymbol] Type argument {i}: symbol={symbolDescription} runtime={FormatType(runtimeArg)} containsGP={runtimeArg.ContainsGenericParameters}");
            }
        }

        for (var i = 0; i < construction.TypeArguments.Length && i < runtimeTypeArguments.Length; i++)
        {
            if (construction.TypeArguments[i] is not TypeParameterSymbol { OwnerKind: TypeParameterOwnerKind.Method } methodTypeParameter)
                continue;

            // Prefer the active runtime mapping first. This lets closure/state-machine
            // lowering remap outer method type parameters onto carrier type parameters
            // without this path forcefully rewriting them back to the original method's
            // generic slots (which produces invalid IL like `!!` inside a display class).
            if (codeGen.TryResolveRuntimeTypeParameter(methodTypeParameter, RuntimeTypeUsage.MethodBody, out var resolvedRuntimeType))
            {
                runtimeTypeArguments[i] = resolvedRuntimeType;
                continue;
            }

            if (methodTypeParameter.DeclaringMethodParameterOwner is MethodSymbol methodSymbol &&
                runtimeTypeArguments[i] is Type runtimeArgument &&
                runtimeArgument.IsGenericParameter &&
                runtimeArgument.DeclaringMethod is null &&
                ConstructedMethodProjection.MethodParameter(methodSymbol, methodTypeParameter.Ordinal, codeGen) is { } remapped)
            {
                runtimeTypeArguments[i] = remapped;
            }
        }

        if (TryResolveFromCachedDefinition(
                construction, codeGen,
                containingClrType,
                isTypeBuilderInstantiation,
                parameterSymbols,
                returnTypeSymbol,
                runtimeTypeArguments,
                out var cached,
                debug))
        {
            return cached;
        }

        const BindingFlags Flags = BindingFlags.Instance | BindingFlags.Static | BindingFlags.Public | BindingFlags.NonPublic;
        var peDefinitionMethod = construction.Definition as PEMethodSymbol;
        var usePeDefinitionSymbolMatch = peDefinitionMethod is not null;

        foreach (var method in methodSearchType.GetMethods(Flags))
        {
            MethodInfo candidate = method;

            if (isTypeBuilderInstantiation)
            {
                try
                {
                    var instantiated = TypeBuilder.GetMethod(containingClrType, method);
                    if (instantiated is null)
                        continue;

                    candidate = instantiated;
                }
                catch (ArgumentException)
                {
                    continue;
                }
            }

            if (!string.Equals(candidate.Name, construction.Definition.Name, StringComparison.Ordinal))
                continue;

            if (candidate.IsGenericMethodDefinition != construction.Definition.IsGenericMethod)
            {
                if (!candidate.IsGenericMethodDefinition)
                    continue;
            }

            if (candidate.IsGenericMethodDefinition)
            {
                if (candidate.GetGenericArguments().Length != runtimeTypeArguments.Length)
                    continue;
                candidate = candidate.MakeGenericMethod(runtimeTypeArguments);
            }
            else if (candidate.ContainsGenericParameters)
            {
                continue;
            }

            var candidateParameters = candidate.GetParameters();
            var methodRuntimeArguments = candidate.IsGenericMethod
                ? candidate.GetGenericArguments()
                : Array.Empty<Type>();
            var typeRuntimeArguments = candidate.DeclaringType is not null && candidate.DeclaringType.IsGenericType
                ? candidate.DeclaringType.GetGenericArguments()
                : Array.Empty<Type>();

            if (usePeDefinitionSymbolMatch)
            {
                var candidateDefinition = candidate.IsGenericMethod && !candidate.IsGenericMethodDefinition
                    ? candidate.GetGenericMethodDefinition()
                    : candidate;

                if (!RuntimeMethodSignature.MatchesDefinition(candidateDefinition, peDefinitionMethod!))
                {
                    if (debug)
                    {
                        Console.Error.WriteLine($"  Rejected candidate {candidate} due to symbol-signature mismatch.");
                    }
                    continue;
                }
            }

            var parametersMatch = ParametersMatch(construction, candidateParameters, parameterSymbols, methodRuntimeArguments, typeRuntimeArguments, codeGen, debug);
            if (!parametersMatch)
            {
                if (debug)
                {
                    Console.Error.WriteLine($"  Rejected candidate {candidate} due to parameter mismatch.");
                    Console.Error.WriteLine($"    Candidate params: {string.Join(", ", candidateParameters.Select(p => p.ParameterType))}");
                }
                continue;
            }

            var normalizedReturnType = RuntimeTypeSubstitution.Apply(candidate.ReturnType, methodRuntimeArguments, typeRuntimeArguments);
            if (!MethodSymbolCodeGenResolver.ReturnTypesMatch(normalizedReturnType, returnTypeSymbol, codeGen))
            {
                if (debug)
                {
                    Console.Error.WriteLine($"  Rejected candidate {candidate} due to return type mismatch: {normalizedReturnType} vs {returnTypeSymbol}.");
                }
                continue;
            }

            return candidate;
        }

        if (debug)
        {
            Console.Error.WriteLine($"[ConstructedMethodSymbol] Unable to resolve '{construction.Definition}' on '{containingClrType}'.");
            Console.Error.WriteLine($"  Parameters: {string.Join(", ", parameterSymbols.Select(p => p.Type.ToString()))}");
            Console.Error.WriteLine($"  Type arguments: {string.Join(", ", construction.TypeArguments.Select(a => a.ToString()))}");
            Console.Error.WriteLine($"  Runtime type arguments: {string.Join(", ", runtimeTypeArguments.Select(t => t?.FullName ?? t?.ToString() ?? "<null>"))}");
        }

        if (runtimeTypeArguments.Length > 0)
        {
            const BindingFlags relaxedFlags = BindingFlags.Instance | BindingFlags.Static | BindingFlags.Public | BindingFlags.NonPublic;

            foreach (var method in methodSearchType.GetMethods(relaxedFlags))
            {
                if (!string.Equals(method.Name, construction.Definition.Name, StringComparison.Ordinal))
                    continue;

                if (!method.IsGenericMethodDefinition)
                    continue;

                if (method.GetGenericArguments().Length != runtimeTypeArguments.Length)
                    continue;

                if (method.GetParameters().Length != parameterSymbols.Length)
                    continue;

                try
                {
                    var relaxed = method.MakeGenericMethod(runtimeTypeArguments);
                    if (debug)
                    {
                        Console.Error.WriteLine($"[ConstructedMethodSymbol] Relaxed generic match for '{construction.Definition}' -> {relaxed}");
                    }
                    return relaxed;
                }
                catch (ArgumentException)
                {
                    continue;
                }
            }
        }

        throw new InvalidOperationException($"Unable to resolve constructed method '{construction.Definition.Name}'.");
    }

    private static bool TryResolveFromCachedDefinition(
        ConstructedMethodSymbol construction,
        CodeGenerator codeGen,
        Type containingClrType,
        bool isTypeBuilderInstantiation,
        ImmutableArray<ParameterSymbol> parameterSymbols,
        TypeSymbol returnTypeSymbol,
        Type[] runtimeTypeArguments,
        out MethodInfo methodInfo,
        bool debug)
    {
        methodInfo = null!;

        if (!TryGetSourceDefinitionSymbol(construction.Definition, out var sourceDefinition))
            return false;

        if (!codeGen.TryGetMemberBuilder(sourceDefinition, construction.TypeArguments, out var member) ||
            member is not MethodInfo definitionMethod)
        {
            if (!codeGen.TryGetMemberBuilder(sourceDefinition, out member) ||
                member is not MethodInfo definitionMethodFromDefinition)
            {
                return false;
            }

            definitionMethod = definitionMethodFromDefinition;
        }

        var candidateDefinition = definitionMethod;

        if (candidateDefinition.IsGenericMethod && !candidateDefinition.IsGenericMethodDefinition)
            candidateDefinition = candidateDefinition.GetGenericMethodDefinition();

        if (isTypeBuilderInstantiation)
        {
            try
            {
                var projected = TypeBuilder.GetMethod(containingClrType, candidateDefinition);
                if (projected is null)
                    return false;
                candidateDefinition = projected;
            }
            catch (ArgumentException)
            {
                return false;
            }
        }

        var candidate = candidateDefinition;

        if (candidate.IsGenericMethodDefinition)
        {
            if (runtimeTypeArguments.Length != candidate.GetGenericArguments().Length)
                return false;

            candidate = candidate.MakeGenericMethod(runtimeTypeArguments);
        }

        if (candidate is MethodBuilder ||
            string.Equals(candidate.GetType().FullName, "System.Reflection.Emit.MethodBuilderInstantiation", StringComparison.Ordinal))
        {
            codeGen.AddMemberBuilder(sourceDefinition, candidate, construction.TypeArguments);
            methodInfo = candidate;
            return true;
        }

        var candidateParameters = candidate.GetParameters();
        var methodRuntimeArguments = candidate.IsGenericMethod
            ? candidate.GetGenericArguments()
            : Array.Empty<Type>();
        var typeRuntimeArguments = candidate.DeclaringType is not null && candidate.DeclaringType.IsGenericType
            ? candidate.DeclaringType.GetGenericArguments()
            : Array.Empty<Type>();

        if (!ParametersMatch(construction, candidateParameters, parameterSymbols, methodRuntimeArguments, typeRuntimeArguments, codeGen, debug))
            return false;

        var normalizedReturnType = RuntimeTypeSubstitution.Apply(candidate.ReturnType, methodRuntimeArguments, typeRuntimeArguments);
        if (!MethodSymbolCodeGenResolver.ReturnTypesMatch(normalizedReturnType, returnTypeSymbol, codeGen))
            return false;

        methodInfo = candidate;
        codeGen.AddMemberBuilder(sourceDefinition, candidate, construction.TypeArguments);
        return true;
    }

    private static bool TryGetSourceDefinitionSymbol(MethodSymbol methodSymbol, out SourceSymbol sourceSymbol)
    {
        switch (methodSymbol)
        {
            case SourceSymbol source:
                sourceSymbol = source;
                return true;
            case AliasSymbol alias when alias.UnderlyingSymbol is MethodSymbol underlyingMethod:
                return TryGetSourceDefinitionSymbol(underlyingMethod, out sourceSymbol);
            default:
                {
                    var originalDefinition = methodSymbol.OriginalDefinition;
                    if (originalDefinition is not null && !ReferenceEquals(originalDefinition, methodSymbol) &&
                        TryGetSourceDefinitionSymbol(originalDefinition, out sourceSymbol))
                    {
                        return true;
                    }

                    var constructedFrom = methodSymbol.ConstructedFrom;
                    if (constructedFrom is not null && !ReferenceEquals(constructedFrom, methodSymbol) &&
                        TryGetSourceDefinitionSymbol(constructedFrom, out sourceSymbol))
                    {
                        return true;
                    }

                    sourceSymbol = null!;
                    return false;
                }
        }
    }

    private static bool ParametersMatch(ConstructedMethodSymbol construction,
        ParameterInfo[] runtimeParameters,
        ImmutableArray<ParameterSymbol> parameterSymbols,
        Type[] methodRuntimeArguments,
        Type[]? typeRuntimeArguments,
        CodeGenerator codeGen,
        bool debug)
    {
        if (runtimeParameters.Length != parameterSymbols.Length)
            return false;

        for (var i = 0; i < runtimeParameters.Length; i++)
        {
            if (!ParameterMatches(construction, runtimeParameters[i], parameterSymbols[i], methodRuntimeArguments, typeRuntimeArguments, codeGen))
            {
                if (debug)
                {
                    var normalized = RuntimeTypeSubstitution.Apply(runtimeParameters[i].ParameterType, methodRuntimeArguments, typeRuntimeArguments);
                    var symbolType = parameterSymbols[i].IsByRefParameter
                        ? parameterSymbols[i].GetByRefElementType()
                        : parameterSymbols[i].Type;
                    Type expected;
                    try
                    {
                        expected = ConstructedMethodProjection.Project(construction, symbolType, codeGen);
                    }
                    catch
                    {
                        expected = TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(symbolType, codeGen);
                    }
                    Console.Error.WriteLine($"    Parameter mismatch at {i}: runtime={normalized} expected={expected} symbol={parameterSymbols[i].Type}");
                }

                return false;
            }
        }

        return true;
    }

    private static bool ParameterMatches(ConstructedMethodSymbol construction,
        ParameterInfo runtimeParameter,
        ParameterSymbol symbolParameter,
        Type[] methodRuntimeArguments,
        Type[]? typeRuntimeArguments,
        CodeGenerator codeGen)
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

        var normalizedRuntimeType = RuntimeTypeSubstitution.Apply(runtimeParameterType, methodRuntimeArguments, typeRuntimeArguments);
        var equivalent = MethodSymbolCodeGenResolver.TypesEquivalent(normalizedRuntimeType, symbolParameterType, codeGen);

        if (!equivalent)
        {
            try
            {
                var projectedSymbolType = ConstructedMethodProjection.Project(construction, symbolParameterType, codeGen);
                if (RuntimeMethodSignature.MatchesType(normalizedRuntimeType, projectedSymbolType))
                    return true;
            }
            catch
            {
                // Reflection builders may not support projection before the type is complete.
            }

            var symbolClrType = TypeSymbolExtensionsForCodeGen.GetClrType(symbolParameterType, codeGen);
            return RuntimeMethodSignature.MatchesType(normalizedRuntimeType, symbolClrType);
        }

        return true;
    }
}

internal static class ConstructedMethodDebugging
{
    public static bool IsEnabled()
    {
        var value = Environment.GetEnvironmentVariable("RAVEN_DEBUG_CONSTRUCTED_METHOD");
        return string.Equals(value, "1", StringComparison.Ordinal);
    }
}
