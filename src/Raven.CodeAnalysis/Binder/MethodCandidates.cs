using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class MethodCandidates
{
    internal static ImmutableArray<TypeSymbol> TypeArguments(InvocationCalleeServices host, GenericNameSyntax generic)
    {
        var inputs = generic.TypeArgumentList.Arguments;
        if (inputs.Count == 0)
            return [];

        var types = ImmutableArray.CreateBuilder<TypeSymbol>(inputs.Count);
        foreach (var input in inputs)
        {
            if (host.TypeExpression(input.Type) is not BoundTypeExpression bound)
                return default;
            types.Add(bound.TypeSymbol);
        }
        return types.MoveToImmutable();
    }

    internal static ImmutableArray<MethodSymbol> Instantiate(Binder scope, ImmutableArray<MethodSymbol> methods,
        ImmutableArray<TypeSymbol> types, GenericNameSyntax generic, bool inferLeading, out bool constraintFailure)
    {
        constraintFailure = false;
        if (methods.IsDefaultOrEmpty)
            return methods;

        // A partial list fixes trailing arguments. Resolve the whole group with the call inputs.
        if (inferLeading)
        {
            foreach (var method in methods)
            {
                if (method.TypeParameters.Length > types.Length)
                    return methods;
            }
        }

        var inputs = generic.TypeArgumentList.Arguments;
        Location ArgumentLocation(int index) => index >= 0 && index < inputs.Count
            ? inputs[index].GetLocation() : generic.GetLocation();

        var builder = ImmutableArray.CreateBuilder<MethodSymbol>(methods.Length);
        TypeSymbol[]? arguments = null;
        var diagnostics = methods.Length == 1 ? scope.Diagnostics : null;
        foreach (var method in methods)
        {
            var parameters = method.TypeParameters;
            if (parameters.Length != types.Length)
                continue;
            if (!GenericArgumentValidation.Validate(scope, diagnostics, method, parameters, types, ArgumentLocation))
            {
                constraintFailure = true;
                continue;
            }

            arguments ??= types.ToArray();
            try
            {
                builder.Add(method.Construct(arguments));
            }
            catch
            {
                // A failed construction does not rule out a later overload.
            }
        }

        // A rejected overload must not report constraints when another candidate survived.
        if (constraintFailure && builder.Count == 0 && diagnostics is null)
        {
            foreach (var method in methods)
            {
                if (method.TypeParameters.Length == types.Length)
                    GenericArgumentValidation.Validate(scope, scope.Diagnostics, method, method.TypeParameters, types, ArgumentLocation);
            }
        }
        return Distinct(builder.DrainToImmutable());
    }

    internal static ImmutableArray<MethodSymbol> Distinct(ImmutableArray<MethodSymbol> methods)
    {
        if (methods.IsDefaultOrEmpty || methods.Length == 1)
            return methods;

        var seen = new HashSet<string>(StringComparer.Ordinal);
        ImmutableArray<MethodSymbol>.Builder? filtered = null;
        for (var i = 0; i < methods.Length; i++)
        {
            var method = methods[i];
            if (seen.Add(method.GetLookupIdentityKey()))
                filtered?.Add(method);
            else if (filtered is null)
            {
                filtered = ImmutableArray.CreateBuilder<MethodSymbol>(methods.Length - 1);
                filtered.AddRange(methods, i);
            }
        }
        return filtered?.DrainToImmutable() ?? methods;
    }

    internal static ImmutableArray<MethodSymbol> Current(ImmutableArray<MethodSymbol> methods)
    {
        if (methods.IsDefaultOrEmpty || methods.Length == 1)
            return methods;

        // Only mixed groups need signature keys.
        var skeletons = 0;
        foreach (var method in methods)
        {
            if (method is SourceMethodSymbol { IsSignatureSkeleton: true })
                skeletons++;
        }
        if (skeletons == 0 || skeletons == methods.Length)
            return methods;

        var completed = new HashSet<string>(StringComparer.Ordinal);
        foreach (var method in methods)
        {
            if (method is not SourceMethodSymbol { IsSignatureSkeleton: true })
                completed.Add(Signature(method));
        }

        var filtered = ImmutableArray.CreateBuilder<MethodSymbol>(methods.Length);
        foreach (var method in methods)
        {
            if (method is not SourceMethodSymbol { IsSignatureSkeleton: true } || !completed.Contains(Signature(method)))
                filtered.Add(method);
        }
        return filtered.Count == methods.Length ? methods : filtered.DrainToImmutable();
    }

    private static string Signature(MethodSymbol method)
    {
        var key = new System.Text.StringBuilder(method.Name).Append(':').Append(method.Arity);
        foreach (var parameter in method.Parameters)
        {
            key.Append(',').Append(parameter.RefKind).Append(':');
            if (parameter.IsVarParams)
                key.Append("params ");
            key.Append(parameter.Type.ToDisplayString());
        }
        return key.ToString();
    }
}
