using System;
using System.Collections.Generic;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ConstructedMethodProjection
{
    internal static Type[] Arguments(ConstructedMethodSymbol construction, CodeGenerator codeGen)
    {
        var symbols = construction.TypeArguments;
        if (symbols.IsDefaultOrEmpty)
            return Type.EmptyTypes;

        // Arguments are in the caller's scope. Reapplying callee substitutions
        // can turn the caller's T inside T? back into T?.
        var visiting = new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance);
        var arguments = new Type[symbols.Length];
        for (var i = 0; i < arguments.Length; i++)
            arguments[i] = Project(null, symbols[i], codeGen, visiting);

        for (var i = 0; i < arguments.Length; i++)
            arguments[i] = NormalizeStateMachineRuntimeType(symbols[i], arguments[i], codeGen);
        return arguments;
    }

    internal static Type? MethodParameter(MethodSymbol method, int ordinal, CodeGenerator codeGen)
    {
        if (SourceMethod(method) is not { } source ||
            !codeGen.TryGetMemberBuilder(source, out var member) ||
            member is not MethodInfo { IsGenericMethod: true } info)
            return null;

        var definition = info.IsGenericMethodDefinition ? info : info.GetGenericMethodDefinition();
        var arguments = definition.GetGenericArguments();
        return (uint)ordinal < (uint)arguments.Length ? arguments[ordinal] : null;
    }

    private static SourceMethodSymbol? SourceMethod(MethodSymbol method)
    {
        if (method is SourceMethodSymbol source)
            return source;

        var underlying = method.UnderlyingSymbol as MethodSymbol;
        if (underlying is not null && !ReferenceEquals(underlying, method) &&
            SourceMethod(underlying) is { } unwrapped)
            return unwrapped;

        var original = method.OriginalDefinition;
        if (original is not null && !ReferenceEquals(original, method) && !ReferenceEquals(original, underlying) &&
            SourceMethod(original) is { } definition)
            return definition;

        var from = method.ConstructedFrom;
        return from is not null && !ReferenceEquals(from, method) && !ReferenceEquals(from, original)
            ? SourceMethod(from)
            : null;
    }

    private static Type NormalizeStateMachineRuntimeType(TypeSymbol symbolArgument, Type runtimeArgument, CodeGenerator codeGen)
    {
        if (symbolArgument is NamedTypeSymbol namedArgument &&
            namedArgument.ConstructedFrom is SynthesizedAsyncStateMachineTypeSymbol stateMachine &&
            runtimeArgument.IsGenericType)
        {
            var asyncRuntimeParameters = new Type?[stateMachine.TypeParameters.Length];

            foreach (var mapping in stateMachine.TypeParameterMappings)
            {
                if (MethodParameter(stateMachine.AsyncMethod, mapping.AsyncParameter.Ordinal, codeGen) is { } asyncRuntime)
                {
                    asyncRuntimeParameters[mapping.StateMachineParameter.Ordinal] = asyncRuntime;
                    continue;
                }

                if (codeGen.TryGetRuntimeTypeForTypeParameter(mapping.AsyncParameter, out var asyncResolved))
                    asyncRuntimeParameters[mapping.StateMachineParameter.Ordinal] = asyncResolved;
            }

            runtimeArgument = RuntimeTypeSubstitution.ApplyStateMachine(runtimeArgument, asyncRuntimeParameters);
        }

        return SubstituteRuntimeTypeUsingSymbol(runtimeArgument, symbolArgument, codeGen);
    }

    private static Type SubstituteRuntimeTypeUsingSymbol(Type runtimeType, TypeSymbol symbolArgument, CodeGenerator codeGen)
    {
        if (runtimeType.IsByRef || runtimeType.IsPointer || runtimeType.IsArray)
        {
            var symbolElement = symbolArgument switch
            {
                RefTypeSymbol reference when runtimeType.IsByRef => reference.ElementType,
                PointerTypeSymbol pointer when runtimeType.IsPointer => pointer.PointedAtType,
                ArrayTypeSymbol array when runtimeType.IsArray => array.ElementType,
                _ => symbolArgument
            };
            var element = runtimeType.GetElementType()!;
            var result = SubstituteRuntimeTypeUsingSymbol(element, symbolElement, codeGen);
            return ReferenceEquals(element, result) ? runtimeType : RuntimeTypeSubstitution.WithElement(runtimeType, result);
        }

        if (runtimeType.IsGenericParameter)
            return Project(null, symbolArgument, codeGen);

        if (!runtimeType.IsGenericType || symbolArgument is not NamedTypeSymbol { IsGenericType: true } named)
            return runtimeType;

        var definition = runtimeType.IsGenericTypeDefinition ? runtimeType : runtimeType.GetGenericTypeDefinition();
        var arguments = runtimeType.GetGenericArguments();
        var symbols = TypeSymbolExtensionsForCodeGen.GetRuntimeTypeArguments(named, definition);
        Type[]? updated = null;
        for (var i = 0; i < arguments.Length && i < symbols.Length; i++)
        {
            var result = SubstituteRuntimeTypeUsingSymbol(arguments[i], symbols[i], codeGen);
            if (!ReferenceEquals(result, arguments[i]))
                (updated ??= (Type[])arguments.Clone())[i] = result;
        }

        return updated is null ? runtimeType : definition.MakeGenericType(updated);
    }

    internal static Type Project(ConstructedMethodSymbol? construction, TypeSymbol symbol, CodeGenerator codeGen)
        => Project(construction, symbol, codeGen, new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance));

    private static Type Project(ConstructedMethodSymbol? construction, TypeSymbol symbol, CodeGenerator codeGen,
        HashSet<TypeSymbol> visiting)
    {
        if (!visiting.Add(symbol))
        {
            if (symbol is TypeParameterSymbol cyclic && codeGen.TryGetRuntimeTypeForTypeParameter(cyclic, out var cached))
                return cached;
            throw new InvalidOperationException($"Detected cyclic type substitution while projecting runtime type for '{symbol}'.");
        }

        try
        {
            if (symbol is TypeParameterSymbol parameter)
            {
                if (construction is not null && construction.TryGetTypeSubstitution(parameter, out var substitution) &&
                    !ReferenceEquals(substitution, parameter))
                    return Project(null, substitution, codeGen, visiting);
                if (codeGen.TryResolveRuntimeTypeParameter(parameter, RuntimeTypeUsage.MethodBody, out var runtime))
                    return runtime;
                if (parameter.OwnerKind == TypeParameterOwnerKind.Method &&
                    parameter.DeclaringMethodParameterOwner is MethodSymbol owner &&
                    MethodParameter(owner, parameter.Ordinal, codeGen) is { } slot)
                    return slot;
                throw new InvalidOperationException($"Unable to resolve runtime type for type parameter '{parameter.Name}'.");
            }

            if (symbol is RefTypeSymbol reference)
                return Project(construction, reference.ElementType, codeGen, visiting).MakeByRefType();

            if (symbol is ArrayTypeSymbol array)
                return RuntimeTypeSubstitution.MakeArray(array, Project(construction, array.ElementType, codeGen, visiting));

            if (symbol is NullableTypeSymbol nullable)
            {
                var underlying = Project(construction, nullable.UnderlyingType, codeGen, visiting);
                return nullable.UnderlyingType.IsValueType ? typeof(Nullable<>).MakeGenericType(underlying) : underlying;
            }

            if (symbol is LiteralTypeSymbol literal)
                return Project(construction, literal.UnderlyingType, codeGen, visiting);

            if (symbol is TupleTypeSymbol tuple)
            {
                var elements = tuple.TupleElements;
                var types = new Type[elements.Length];
                for (var i = 0; i < types.Length; i++)
                    types[i] = Project(construction, elements[i].Type, codeGen, visiting);
                return TypeSymbolExtensionsForCodeGen.GetValueTupleClrType(types, codeGen.Compilation);
            }

            if (symbol is NamedTypeSymbol { IsGenericType: true, IsUnboundGenericType: false } named)
            {
                var definition = named.ConstructedFrom as NamedTypeSymbol;
                var runtimeDefinition = definition is not null && !SymbolEqualityComparer.Default.Equals(definition, named)
                    ? Project(construction, definition, codeGen, visiting)
                    : TypeSymbolExtensionsForCodeGen.GetClrType(named, codeGen);
                if (!runtimeDefinition.IsGenericTypeDefinition)
                    return runtimeDefinition;

                var symbols = TypeSymbolExtensionsForCodeGen.GetRuntimeTypeArguments(named, runtimeDefinition);
                var arguments = new Type[symbols.Length];
                for (var i = 0; i < arguments.Length; i++)
                    arguments[i] = Project(construction, symbols[i], codeGen, visiting);
                return runtimeDefinition.MakeGenericType(arguments);
            }

            return TypeSymbolExtensionsForCodeGen.GetClrType(symbol, codeGen);
        }
        finally
        {
            visiting.Remove(symbol);
        }
    }
}
