using System;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// Resolve PE declarations in the reflection context selected for this emission.
internal static class ImportedMemberResolver
{
    internal static MethodInfo GetMethodInfo(PEMethodSymbol symbol, CodeGenerator codeGen)
    {
        var owner = GetOwner(symbol, codeGen);
        var flags = GetFlags(symbol);
        var candidates = Candidates(owner, symbol.MetadataName, flags);
        foreach (var member in candidates)
        {
            if (member is MethodInfo method && RuntimeMemberSignature.MatchesMethod(method, symbol, codeGen))
                return method;
        }

        if (owner.IsGenericTypeDefinition && InferOwner(owner, symbol, candidates, flags, codeGen) is { } constructed)
            return constructed;

        throw new InvalidOperationException($"Unable to resolve runtime MethodInfo for '{symbol}' on '{owner}'.");
    }

    internal static ConstructorInfo GetConstructorInfo(PEMethodSymbol symbol, CodeGenerator codeGen)
    {
        if (!symbol.IsConstructor && symbol.MethodKind != MethodKind.StaticConstructor)
            throw new InvalidOperationException($"Symbol '{symbol}' is not a constructor.");

        var owner = GetOwner(symbol, codeGen);
        foreach (var candidate in owner.GetConstructors(GetFlags(symbol)))
        {
            if (RuntimeMemberSignature.MatchesConstructor(candidate, symbol, codeGen))
                return candidate;
        }

        throw new InvalidOperationException($"Unable to resolve runtime ConstructorInfo for '{symbol}' on '{owner}'.");
    }

    private static Type GetOwner(PEMethodSymbol symbol, CodeGenerator codeGen)
    {
        var containing = symbol.ContainingType ??
            throw new InvalidOperationException($"Method symbol '{symbol}' is missing a containing type.");
        var owner = TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(containing, codeGen);

        // A closed metadata declaration can be registered on the open symbol.
        // Parameterless members and unused slots cannot recover the owner by inference.
        if (owner.IsGenericTypeDefinition &&
            symbol.ReflectionMethodBase.DeclaringType is { IsConstructedGenericType: true, ContainsGenericParameters: false } declared &&
            RuntimeMethodSignature.MatchesType(owner, declared.GetGenericTypeDefinition()) &&
            codeGen.Compilation.GetType(declared) is { TypeKind: not TypeKind.Error } closed)
        {
            var projected = TypeSymbolExtensionsForCodeGen.GetClrType(closed, codeGen);
            if (projected.IsConstructedGenericType && projected.GetGenericTypeDefinition() == owner)
                return projected;
        }

        return owner;
    }

    private static BindingFlags GetFlags(MethodSymbol symbol) =>
        BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.DeclaredOnly |
        (symbol.IsStatic ? BindingFlags.Static : BindingFlags.Instance);

    private static MemberInfo[] Candidates(Type owner, string name, BindingFlags flags)
    {
        var direct = owner.GetMember(name, MemberTypes.Method, flags);
        // Some reflection providers only support enumeration. Both passes check the name.
        return direct.Length != 0 ? direct : owner.GetMethods(flags);
    }

    private static MethodInfo? InferOwner(Type owner, PEMethodSymbol symbol, MemberInfo[] candidates,
        BindingFlags flags, CodeGenerator codeGen)
    {
        var arity = owner.GetGenericArguments().Length;
        var parameters = symbol.Parameters;
        foreach (var member in candidates)
        {
            if (member is not MethodInfo method || method.Name != symbol.MetadataName || method.IsStatic != symbol.IsStatic ||
                method.IsGenericMethod != symbol.IsGenericMethod ||
                method.IsGenericMethod && method.GetGenericArguments().Length != symbol.TypeParameters.Length)
                continue;

            var actual = method.GetParameters();
            if (actual.Length != parameters.Length)
                continue;

            var slots = new Type?[arity];
            for (var i = 0; i < actual.Length; i++)
                Infer(actual[i].ParameterType, parameters[i].Type, slots, codeGen);
            Infer(method.ReturnType, symbol.ReturnType, slots, codeGen);
            if (Array.IndexOf(slots, null) >= 0)
                continue;

            Type constructed;
            try
            {
                constructed = owner.MakeGenericType(slots!);
            }
            catch (ArgumentException)
            {
                // Inference from a different overload can violate owner constraints.
                continue;
            }

            foreach (var projected in Candidates(constructed, symbol.MetadataName, flags))
            {
                if (projected is MethodInfo candidate && candidate.MetadataToken == method.MetadataToken &&
                    candidate.Module.ModuleVersionId == method.Module.ModuleVersionId &&
                    RuntimeMemberSignature.MatchesMethod(candidate, symbol, codeGen))
                    return candidate;
            }
        }

        return null;
    }

    private static void Infer(Type runtime, TypeSymbol symbol, Type?[] slots, CodeGenerator codeGen)
    {
        if (runtime.IsByRef)
        {
            var element = symbol is RefTypeSymbol reference ? reference.ElementType : symbol.GetNonNullableType();
            Infer(runtime.GetElementType()!, element, slots, codeGen);
            return;
        }

        if (runtime.IsArray)
        {
            if (symbol.GetNonNullableType() is ArrayTypeSymbol array &&
                runtime.GetArrayRank() == array.Rank && runtime.IsSZArray == array.IsSZArray)
                Infer(runtime.GetElementType()!, array.ElementType, slots, codeGen);
            return;
        }

        if (runtime.IsGenericParameter)
        {
            if (runtime.IsGenericMethodParameter)
                return;

            var ordinal = runtime.GenericParameterPosition;
            if ((uint)ordinal < (uint)slots.Length)
                slots[ordinal] ??= TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(symbol, codeGen);
            return;
        }

        if (!runtime.IsGenericType || symbol is not NamedTypeSymbol named)
            return;

        var arguments = runtime.GetGenericArguments();
        var symbols = named.TypeArguments;
        if (arguments.Length != symbols.Length)
            return;

        for (var i = 0; i < arguments.Length; i++)
            Infer(arguments[i], symbols[i], slots, codeGen);
    }
}
