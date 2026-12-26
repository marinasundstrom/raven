using System;
using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// Match runtime members against semantic symbols within the current .NET emission.
internal static class RuntimeMemberSignature
{
    internal static bool MatchesMethod(MethodInfo candidate, MethodSymbol symbol, CodeGenerator codeGen)
    {
        if (!MatchesMember(candidate, symbol, codeGen) ||
            candidate.IsGenericMethod != symbol.IsGenericMethod ||
            candidate.IsGenericMethod && candidate.GetGenericArguments().Length != symbol.TypeParameters.Length)
            return false;

        // A PE method can expose substituted symbol parameters while its metadata
        // signature still names the slots on the generic definition.
        if (symbol is PEMethodSymbol { ReflectionMethodBase: MethodInfo metadata })
            return RuntimeMethodSignature.Matches(candidate, metadata);

        return ParametersMatch(candidate.GetParameters(), symbol.Parameters, codeGen) &&
            ReturnTypesMatch(candidate.ReturnType, symbol.ReturnType, codeGen);
    }

    internal static bool MatchesConstructor(ConstructorInfo candidate, MethodSymbol symbol, CodeGenerator codeGen)
        => MatchesMember(candidate, symbol, codeGen) && ParametersMatch(candidate.GetParameters(), symbol.Parameters, codeGen);

    private static bool MatchesMember(MethodBase candidate, MethodSymbol symbol, CodeGenerator codeGen)
    {
        if (candidate.Name != symbol.MetadataName || candidate.IsStatic != symbol.IsStatic ||
            candidate.DeclaringType is not { } runtime || symbol.ContainingType is not { } owner)
            return false;

        var expected = TypeSymbolExtensionsForCodeGen.GetClrTypeTreatingUnitAsVoid(owner, codeGen);
        return runtime == expected ||
            runtime.IsGenericTypeDefinition && expected.IsGenericType && runtime == expected.GetGenericTypeDefinition() ||
            runtime.IsGenericType && expected.IsGenericTypeDefinition && runtime.GetGenericTypeDefinition() == expected;
    }

    private static bool ParametersMatch(ParameterInfo[] parameters, ImmutableArray<ParameterSymbol> symbols, CodeGenerator codeGen)
    {
        if (parameters.Length != symbols.Length)
            return false;

        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            var symbol = symbols[i];
            var runtime = parameter.ParameterType;
            var expected = symbol.Type;
            if (RefKindFacts.IsByRef(symbol.RefKind))
            {
                if (!runtime.IsByRef || symbol.RefKind == RefKind.Out && !parameter.IsOut)
                    return false;

                runtime = runtime.GetElementType() ?? runtime;
                expected = symbol.GetByRefElementType();
            }

            if (!TypesEquivalent(runtime, expected, codeGen))
                return false;
        }

        return true;
    }

    internal static bool ReturnTypesMatch(Type runtime, TypeSymbol symbol, CodeGenerator codeGen)
        => symbol.SpecialType == SpecialType.System_Void
            ? runtime == typeof(void)
            : TypesEquivalent(runtime, symbol, codeGen);

    internal static bool TypesEquivalent(Type runtime, TypeSymbol symbol, CodeGenerator codeGen)
    {
        if (symbol is TypeParameterSymbol)
            return RuntimeMethodSignature.MatchesSymbol(runtime, symbol);

        if (symbol.SpecialType == SpecialType.System_Unit)
            return runtime == typeof(void) || codeGen.UnitType is { } unit && SameRuntimeType(runtime, unit);

        if (symbol is NamedTypeSymbol named && named.TupleElements is { IsDefaultOrEmpty: false } elements)
            return MatchesTuple(runtime, elements, codeGen);

        return SameRuntimeType(runtime, TypeSymbolExtensionsForCodeGen.GetClrType(symbol, codeGen));
    }

    private static bool SameRuntimeType(Type left, Type right)
    {
        if (left == right)
            return true;

        if (left.IsByRef || right.IsByRef || left.IsPointer || right.IsPointer || left.IsArray || right.IsArray)
        {
            if (left.IsByRef != right.IsByRef || left.IsPointer != right.IsPointer ||
                (left.IsArray || right.IsArray) && !RuntimeMethodSignature.SameArrayShape(left, right))
                return false;

            return left.GetElementType() is { } first && right.GetElementType() is { } second &&
                SameRuntimeType(first, second);
        }

        if (left.IsGenericParameter || right.IsGenericParameter)
            return RuntimeMethodSignature.MatchesType(left, right);

        // Compare definitions before considering arguments. Closing an unrelated
        // definition can throw on its arity or constraints during overload lookup.
        if (!left.IsGenericType || !right.IsGenericType || left.GetGenericTypeDefinition() != right.GetGenericTypeDefinition())
            return false;
        if (left.IsGenericTypeDefinition || right.IsGenericTypeDefinition)
            return true;

        var arguments = left.GetGenericArguments();
        var expected = right.GetGenericArguments();
        if (arguments.Length != expected.Length)
            return false;
        for (var i = 0; i < arguments.Length; i++)
        {
            if (!SameRuntimeType(arguments[i], expected[i]))
                return false;
        }

        return true;
    }

    private static bool MatchesTuple(Type runtime, ImmutableArray<FieldSymbol> elements, CodeGenerator codeGen)
    {
        // Each eight-argument ValueTuple carries its remaining elements in Rest.
        var index = 0;
        while (runtime.IsGenericType)
        {
            var definition = runtime.GetGenericTypeDefinition();
            var name = definition.FullName ?? definition.Name;
            if (!name.StartsWith("System.ValueTuple`", StringComparison.Ordinal))
                return false;

            var arguments = runtime.GetGenericArguments();
            var count = arguments.Length == 8 ? 7 : arguments.Length;
            if (count > 7 || count > elements.Length - index)
                return false;
            for (var i = 0; i < count; i++)
            {
                if (!TypesEquivalent(arguments[i], elements[index++].Type, codeGen))
                    return false;
            }

            if (arguments.Length != 8)
                return index == elements.Length;
            runtime = arguments[7];
        }

        return false;
    }
}
