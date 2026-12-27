using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal readonly struct MethodParameterEmission(ImmutableArray<ParameterSymbol> parameters, ParameterBuilder[] builders)
{
    internal static Type[] Types(TypeGenerator host, ImmutableArray<ParameterSymbol> parameters, Type? closureType)
    {
        var offset = closureType is null ? 0 : 1;
        var count = parameters.Length + offset;
        if (count == 0)
            return Type.EmptyTypes;

        var types = new Type[count];
        if (closureType is not null)
            types[0] = closureType;

        for (var i = 0; i < parameters.Length; i++)
            types[i + offset] = host.GetParameterClrType(parameters[i]);

        return types;
    }

    internal static MethodParameterEmission Define(CodeGenerator codeGen, MethodBase method,
        ImmutableArray<ParameterSymbol> parameters, Type? closureType)
    {
        // Metadata starts at one. Only the emitted signature includes the closure.
        var position = 1;
        if (closureType is not null && method is MethodBuilder builder)
            builder.DefineParameter(position++, ParameterAttributes.None, "<closure>");

        var builders = parameters.IsEmpty ? Array.Empty<ParameterBuilder>() : new ParameterBuilder[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
            builders[i] = ParameterMetadataEmission.Define(codeGen, method, position + i, parameters[i]);

        return new MethodParameterEmission(parameters, builders);
    }

    internal ParameterBuilder Find(ParameterSymbol parameter)
    {
        for (var i = 0; i < parameters.Length; i++)
        {
            var candidate = parameters[i];
            if (ReferenceEquals(candidate, parameter) || SymbolEqualityComparer.Default.Equals(candidate, parameter))
                return builders[i];
        }

        // Primary constructor binding can supply a parameter from an earlier declaration.
        // Fall back to its name only when exactly one emitted parameter matches.
        var name = parameter.Name;
        ParameterBuilder? match = null;
        for (var i = 0; i < parameters.Length; i++)
        {
            if (parameters[i].Name != name)
                continue;
            if (match is not null)
                throw new KeyNotFoundException($"Missing parameter builder for '{name}'.");

            match = builders[i];
        }

        return match ?? throw new KeyNotFoundException($"Missing parameter builder for '{name}'.");
    }
}
