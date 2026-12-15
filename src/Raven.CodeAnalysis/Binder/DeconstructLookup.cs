using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface DeconstructLookupServices
{
    IEnumerable<MethodSymbol> InstanceCandidates(TypeSymbol input);
    IEnumerable<MethodSymbol> ExtensionCandidates(TypeSymbol input);
    bool AcceptsReceiver(TypeSymbol receiver, TypeSymbol input);
}

internal readonly record struct DeconstructLookupResult(MethodSymbol? Method, int? Arity);

internal static class DeconstructLookup
{
    internal static DeconstructLookupResult Find(DeconstructLookupServices services, TypeSymbol input, int count)
    {
        // Keep the first viable arity only for diagnostics if no overload matches.
        int? fallback = null;
        foreach (var method in services.InstanceCandidates(input))
        {
            if (method.IsStatic || method.MethodKind != MethodKind.Ordinary)
                continue;

            var parameters = method.Parameters;
            if (fallback.HasValue && parameters.Length != count)
                continue;
            if (method.ReturnType.SpecialType != SpecialType.System_Unit || !AllOutputs(parameters, 0))
                continue;

            if (parameters.Length == count)
                return new(method, count);
            fallback = parameters.Length;
        }

        foreach (var method in services.ExtensionCandidates(input))
        {
            if (!method.IsExtensionMethod || !method.IsStatic || method.MethodKind != MethodKind.Ordinary)
                continue;

            var parameters = method.Parameters;
            var outputs = parameters.Length - 1;
            if (outputs < 0 || (fallback.HasValue && outputs != count))
                continue;
            if (parameters[0].RefKind != RefKind.None || method.ReturnType.SpecialType != SpecialType.System_Unit ||
                !AllOutputs(parameters, 1) || !services.AcceptsReceiver(parameters[0].Type, input))
                continue;

            if (outputs == count)
                return new(method, count);
            fallback = outputs;
        }

        return new(null, fallback);
    }

    private static bool AllOutputs(ImmutableArray<ParameterSymbol> parameters, int start)
    {
        for (var i = start; i < parameters.Length; i++)
        {
            if (parameters[i].RefKind != RefKind.Out)
                return false;
        }
        return true;
    }
}
