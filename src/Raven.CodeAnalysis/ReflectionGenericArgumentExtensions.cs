using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class ReflectionGenericArgumentExtensions
{
    /// <summary>
    /// Slices the flat generic argument list into per-level slices using each level's declared arity.
    /// Outer-to-inner order.
    /// </summary>
    public static Type[][] SliceGenericArgumentsPerLevel(this Type innermost, IReadOnlyList<Type> chain)
    {
        var arities = chain.Select(x => x.DeclaredArity()).ToArray();

        var flat = (innermost.IsGenericType || innermost.ContainsGenericParameters)
            ? innermost.GetGenericArguments()
            : Type.EmptyTypes;

        var result = new Type[arities.Length][];
        var pos = 0;

        for (int i = 0; i < arities.Length; i++)
        {
            var n = arities[i];
            if (n == 0)
            {
                result[i] = Array.Empty<Type>();
                continue;
            }

            result[i] = flat.Skip(pos).Take(n).ToArray();
            pos += n;
        }

        return result;
    }
}
