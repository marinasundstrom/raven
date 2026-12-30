using System;
using System.Collections.Immutable;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TypeParameterEmission
{
    internal static ImmutableArray<TypeParameterSymbol> Define(CodeGenerator codeGen, TypeBuilder builder, NamedTypeSymbol type)
    {
        var inherited = Inherited(type.ContainingType, builder.DeclaringType);
        var parameters = Combine(inherited, type.TypeParameters);
        if (!parameters.IsDefaultOrEmpty)
        {
            var names = new string[parameters.Length];
            for (var i = 0; i < parameters.Length; i++)
                names[i] = parameters[i].Name;

            codeGen.RegisterGenericParameters(parameters, builder.DefineGenericParameters(names));
        }

        return inherited;
    }

    private static ImmutableArray<TypeParameterSymbol> Inherited(NamedTypeSymbol? owner, Type? runtimeOwner)
    {
        // Hoisted cases and non-generic extension containers end the runtime scope.
        if (owner is null || runtimeOwner is null ||
            (!runtimeOwner.IsGenericTypeDefinition && !runtimeOwner.ContainsGenericParameters))
            return ImmutableArray<TypeParameterSymbol>.Empty;

        return Combine(Inherited(owner.ContainingType, runtimeOwner.DeclaringType), owner.TypeParameters);
    }

    private static ImmutableArray<TypeParameterSymbol> Combine(
        ImmutableArray<TypeParameterSymbol> inherited, ImmutableArray<TypeParameterSymbol> declared)
    {
        if (declared.IsDefaultOrEmpty)
            return inherited;

        return inherited.IsDefaultOrEmpty ? declared : inherited.AddRange(declared);
    }
}
