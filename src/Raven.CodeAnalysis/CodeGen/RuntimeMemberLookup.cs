using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class RuntimeMemberLookup
{
    internal static MethodInfo? TryResolveMethod(MethodSymbol symbol, Type owner, CodeGenerator codeGen)
        => TryResolve(symbol, owner, codeGen, constructor: false) as MethodInfo;

    internal static ConstructorInfo? TryResolveConstructor(MethodSymbol symbol, Type owner, CodeGenerator codeGen)
        => TryResolve(symbol, owner, codeGen, constructor: true) as ConstructorInfo;

    private static MethodBase? TryResolve(MethodSymbol symbol, Type owner, CodeGenerator codeGen, bool constructor)
    {
        try
        {
            // Match the declaration before substitution can collapse distinct overloads.
            if (owner.IsConstructedGenericType)
            {
                var definition = owner.GetGenericTypeDefinition();
                var original = symbol.OriginalDefinition ?? symbol;
                var member = Find(original, definition, codeGen, constructor);
                if (member is MethodInfo method)
                    return RuntimeMemberMapping.TryMapMethod(owner, method);
                if (member is ConstructorInfo ctor)
                    return RuntimeMemberMapping.TryMapConstructor(owner, ctor);
            }

            // Some wrappers only expose their substituted signature.
            return Find(symbol, owner, codeGen, constructor);
        }
        catch (NotSupportedException)
        {
            // An unfinished type may require the registered source builder instead.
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

    private static MethodBase? Find(MethodSymbol symbol, Type owner, CodeGenerator codeGen, bool constructor)
    {
        var flags = BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.DeclaredOnly |
            (symbol.IsStatic ? BindingFlags.Static : BindingFlags.Instance);
        if (constructor)
        {
            foreach (var candidate in owner.GetConstructors(flags))
            {
                if (RuntimeMemberSignature.MatchesConstructor(candidate, symbol, codeGen))
                    return candidate;
            }
        }
        else
        {
            foreach (var member in owner.GetMember(symbol.MetadataName, MemberTypes.Method, flags))
            {
                if (member is MethodInfo candidate && RuntimeMemberSignature.MatchesMethod(candidate, symbol, codeGen))
                    return candidate;
            }
        }

        return null;
    }

    internal static ConstructorInfo GetConstructedConstructor(ConstructedMethodSymbol symbol, CodeGenerator codeGen)
    {
        var original = MethodSymbolCodeGenResolver.GetClrConstructorInfo(symbol.Definition, codeGen);
        // Constructors have no method arguments. Their substitutions belong to the owner.
        if (symbol.ContainingType is not ConstructedNamedTypeSymbol containing)
            return original;

        var owner = codeGen.RuntimeSymbolResolver.GetType(containing, true, RuntimeTypeUsage.MethodBody);
        return RuntimeMemberMapping.TryMapConstructor(owner, original) ??
            TryResolveConstructor(symbol, owner, codeGen) ?? original;
    }

    internal static ConstructorInfo EnsureClosedConstructor(MethodSymbol symbol, ConstructorInfo resolved, CodeGenerator codeGen)
    {
        if (symbol.ContainingType is not { } containing || !RuntimeGenericScope.NeedsClosureFix(resolved))
            return resolved;

        try
        {
            var owner = codeGen.RuntimeSymbolResolver.GetType(containing, true, RuntimeTypeUsage.MethodBody);
            if (resolved.DeclaringType == owner)
                return resolved;

            var original = resolved;
            if (resolved.DeclaringType is { IsConstructedGenericType: true } declaring &&
                declaring.GetGenericTypeDefinition() is TypeBuilder builder && !builder.IsCreated())
            {
                // Generated carriers cannot enumerate their constructors before completion.
                if (symbol.OriginalDefinition is not SourceMethodSymbol source ||
                    !codeGen.TryGetMemberBuilder(source, out var member) ||
                    member is not ConstructorInfo sourceConstructor)
                    return resolved;

                original = sourceConstructor;
            }

            if (RuntimeMemberMapping.TryMapConstructor(owner, original) is { } mapped)
                return mapped;

            return FindConstructorByParameters(symbol, owner, codeGen) ?? resolved;
        }
        catch (NotSupportedException)
        {
            return resolved;
        }
        catch (ArgumentException)
        {
            return resolved;
        }
        catch (InvalidOperationException)
        {
            return resolved;
        }
    }

    internal static ConstructorInfo? FindConstructorByParameters(MethodSymbol symbol, Type owner, CodeGenerator codeGen)
    {
        try
        {
            var parameters = symbol.Parameters;
            var types = parameters.IsEmpty ? Type.EmptyTypes : new Type[parameters.Length];
            for (var i = 0; i < parameters.Length; i++)
                types[i] = ConstructorParameterType(parameters[i], codeGen);

            return owner.GetConstructor(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic,
                binder: null, types: types, modifiers: null);
        }
        catch (NotSupportedException)
        {
            return null;
        }
    }

    internal static Type ConstructorParameterType(ParameterSymbol parameter, CodeGenerator codeGen)
    {
        var byRef = RefKindFacts.IsByRef(parameter.RefKind);
        var element = byRef ? parameter.GetByRefElementType() : parameter.Type;
        var runtime = element is TypeParameterSymbol slot &&
            codeGen.TryResolveRuntimeTypeParameter(slot, RuntimeTypeUsage.MethodBody, out var active)
            ? active
            : TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(element, codeGen);

        return byRef ? runtime.MakeByRefType() : runtime;
    }
}
