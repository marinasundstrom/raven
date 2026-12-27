using System;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class MethodTypeParameterEmission
{
    internal static ImmutableArray<TypeParameterSymbol> LexicalParameters(TypeGenerator host, MethodSymbol method,
        ImmutableArray<TypeParameterSymbol> aliases)
    {
        var lexical = host.GetLexicalMethodTypeParameters(method);
        if (lexical.IsDefaultOrEmpty || (lexical.Length == 1 && aliases.IsDefaultOrEmpty))
            return lexical;

        return lexical.Except<TypeParameterSymbol>(aliases, SymbolEqualityComparer.Default).ToImmutableArray();
    }

    internal static GenericTypeParameterBuilder[]? Define(MethodBuilder builder,
        ImmutableArray<TypeParameterSymbol> extension, ImmutableArray<TypeParameterSymbol> lexical,
        MethodSymbol method, out ImmutableArray<TypeParameterSymbol> parameters)
    {
        var declared = method.TypeParameters;
        if (!extension.IsDefaultOrEmpty && (HasPrefix(declared, extension) ||
            method.ContainingType is NamedTypeSymbol { IsGenericType: true } owner && HasPrefix(owner.TypeParameters, extension)))
            extension = [];

        // Keep the entire signature in declaration order. Constraints can refer to other slots.
        parameters = Combine(extension, lexical, declared);
        if (parameters.IsDefaultOrEmpty)
            return null;

        var names = new string[parameters.Length];
        for (var i = 0; i < names.Length; i++)
            names[i] = parameters[i].Name;

        return builder.DefineGenericParameters(names);
    }

    private static bool HasPrefix(ImmutableArray<TypeParameterSymbol> parameters, ImmutableArray<TypeParameterSymbol> prefix)
    {
        if (parameters.Length < prefix.Length)
            return false;

        for (var i = 0; i < prefix.Length; i++)
        {
            if (parameters[i].Name != prefix[i].Name)
                return false;
        }

        return true;
    }

    private static ImmutableArray<TypeParameterSymbol> Combine(ImmutableArray<TypeParameterSymbol> extension,
        ImmutableArray<TypeParameterSymbol> lexical, ImmutableArray<TypeParameterSymbol> declared)
    {
        if (extension.IsEmpty)
            return lexical.IsEmpty ? declared : lexical.AddRange(declared);
        if (lexical.IsEmpty)
            return extension.AddRange(declared);

        var all = ImmutableArray.CreateBuilder<TypeParameterSymbol>(extension.Length + lexical.Length + declared.Length);
        all.AddRange(extension);
        all.AddRange(lexical);
        all.AddRange(declared);
        return all.MoveToImmutable();
    }
}
