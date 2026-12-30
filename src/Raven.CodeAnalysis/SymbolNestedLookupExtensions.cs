using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class SymbolNestedLookupExtensions
{
    /// <summary>
    /// Finds a nested type symbol under <paramref name="containing"/> that corresponds to the runtime nested type.
    /// Matching is based on simple name + declared arity (not total runtime arity).
    /// </summary>
    public static NamedTypeSymbol? FindNestedTypeForRuntime(this NamedTypeSymbol containing, Type runtimeNestedType)
    {
        var (name, declaredArity) = runtimeNestedType.NestedNameAndDeclaredArity();

        NamedTypeSymbol? bestNameOnly = null;

        foreach (var candidate in containing.GetMembers().OfType<NamedTypeSymbol>())
        {
            if (!string.Equals(candidate.Name, name, StringComparison.Ordinal))
                continue;
            if (candidate.Arity == declaredArity)
                return candidate;
            bestNameOnly ??= candidate;
        }

        return bestNameOnly;
    }
}
