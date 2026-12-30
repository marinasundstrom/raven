using System;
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
                !runtimeArgument.IsGenericMethodParameter &&
                ConstructedMethodProjection.MethodParameter(methodSymbol, methodTypeParameter.Ordinal, codeGen) is { } remapped)
            {
                runtimeTypeArguments[i] = remapped;
            }
        }

        var cached = ResolveCached(construction, codeGen, containingClrType, isTypeBuilderInstantiation, runtimeTypeArguments, debug);
        if (cached is not null)
            return cached;

        const BindingFlags Flags = BindingFlags.Instance | BindingFlags.Static | BindingFlags.Public | BindingFlags.NonPublic;
        var definition = construction.Definition;
        // A projected owner already contains the caller's slots. Match the open
        // metadata signature before projection so we never substitute them again.
        var projectedDefinition = isTypeBuilderInstantiation ? construction.OriginalDefinition as PEMethodSymbol : null;
        var methods = methodSearchType.GetMethods(Flags);
        foreach (var method in methods)
        {
            if (method.Name != definition.Name || method.IsGenericMethodDefinition != definition.IsGenericMethod)
                continue;

            // MakeGenericMethod enforces constraints immediately. An unrelated
            // overload must not reject arguments selected for the bound method.
            if ((projectedDefinition ?? definition) is PEMethodSymbol imported && !RuntimeMethodSignature.MatchesDefinition(method, imported))
            {
                if (debug)
                    Console.Error.WriteLine($"  Rejected candidate {method} due to symbol-signature mismatch.");
                continue;
            }

            var candidate = CloseMethod(method, containingClrType, isTypeBuilderInstantiation, runtimeTypeArguments);
            if (candidate is null || (!candidate.IsGenericMethod && candidate.ContainsGenericParameters))
                continue;

            if (projectedDefinition is not null || Matches(construction, candidate, codeGen, debug))
                return candidate;
        }

        if (debug)
        {
            Console.Error.WriteLine($"[ConstructedMethodSymbol] Unable to resolve '{construction.Definition}' on '{containingClrType}'.");
            Console.Error.WriteLine($"  Parameters: {string.Join(", ", parameterSymbols.Select(p => p.Type.ToString()))}");
            Console.Error.WriteLine($"  Type arguments: {string.Join(", ", construction.TypeArguments.Select(a => a.ToString()))}");
            Console.Error.WriteLine($"  Runtime type arguments: {string.Join(", ", runtimeTypeArguments.Select(t => t?.FullName ?? t?.ToString() ?? "<null>"))}");
        }

        // A metadata definition is authoritative. Never substitute another
        // overload just because its name and parameter count happen to match.
        if (runtimeTypeArguments.Length > 0 && projectedDefinition is null && definition is not PEMethodSymbol)
        {
            foreach (var method in methods)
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
                    var relaxed = CloseMethod(method, containingClrType, isTypeBuilderInstantiation, runtimeTypeArguments);
                    if (relaxed is null)
                        continue;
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

    private static MethodInfo? CloseMethod(MethodInfo method, Type owner, bool projectOwner, Type[] arguments)
    {
        if (projectOwner)
        {
            try
            {
                method = TypeBuilder.GetMethod(owner, method);
            }
            catch (ArgumentException)
            {
                return null;
            }
        }

        if (!method.IsGenericMethodDefinition)
            return method;

        return method.GetGenericArguments().Length == arguments.Length ? method.MakeGenericMethod(arguments) : null;
    }

    private static MethodInfo? ResolveCached(ConstructedMethodSymbol construction, CodeGenerator codeGen,
        Type owner, bool projectOwner, Type[] arguments, bool debug)
    {
        if (SourceDefinition(construction.Definition) is not { } source)
            return null;

        var definition = codeGen.TryGetMemberBuilder(source, construction.TypeArguments, out var cached)
            ? cached as MethodInfo : null;
        if (definition is null && codeGen.TryGetMemberBuilder(source, out var builder))
            definition = builder as MethodInfo;
        if (definition is null)
            return null;

        if (definition.IsGenericMethod && !definition.IsGenericMethodDefinition)
            definition = definition.GetGenericMethodDefinition();

        var candidate = CloseMethod(definition, owner, projectOwner, arguments);
        if (candidate is null)
            return null;

        if (candidate is not MethodBuilder && candidate.GetType().FullName != "System.Reflection.Emit.MethodBuilderInstantiation" &&
            !Matches(construction, candidate, codeGen, debug))
            return null;

        codeGen.AddMemberBuilder(source, candidate, construction.TypeArguments);
        return candidate;
    }

    private static SourceSymbol? SourceDefinition(MethodSymbol method)
    {
        if (method is SourceSymbol source)
            return source;
        if (method is AliasSymbol { UnderlyingSymbol: MethodSymbol underlying } && !ReferenceEquals(underlying, method))
            return SourceDefinition(underlying);

        var original = method.OriginalDefinition;
        if (original is not null && !ReferenceEquals(original, method) && SourceDefinition(original) is { } definition)
            return definition;

        var from = method.ConstructedFrom;
        return from is not null && !ReferenceEquals(from, method) && !ReferenceEquals(from, original)
            ? SourceDefinition(from)
            : null;
    }

    private static bool Matches(ConstructedMethodSymbol construction, MethodInfo candidate, CodeGenerator codeGen, bool debug)
    {
        var parameters = candidate.GetParameters();
        var arguments = candidate.IsGenericMethod ? candidate.GetGenericArguments() : Type.EmptyTypes;
        var ownerArguments = candidate.DeclaringType is { IsGenericType: true } owner
            ? owner.GetGenericArguments() : Type.EmptyTypes;

        if (!ParametersMatch(construction, parameters, construction.Parameters, arguments, ownerArguments, codeGen, debug))
        {
            if (debug)
            {
                Console.Error.WriteLine($"  Rejected candidate {candidate} due to parameter mismatch.");
                Console.Error.WriteLine($"    Candidate params: {string.Join(", ", parameters.Select(p => p.ParameterType))}");
            }
            return false;
        }

        var result = RuntimeTypeSubstitution.Apply(candidate.ReturnType, arguments, ownerArguments);
        if (RuntimeMemberSignature.ReturnTypesMatch(result, construction.ReturnType, codeGen))
            return true;
        if (debug)
            Console.Error.WriteLine($"  Rejected candidate {candidate} due to return type mismatch: {result} vs {construction.ReturnType}.");
        return false;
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
        var equivalent = RuntimeMemberSignature.TypesEquivalent(normalizedRuntimeType, symbolParameterType, codeGen);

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
