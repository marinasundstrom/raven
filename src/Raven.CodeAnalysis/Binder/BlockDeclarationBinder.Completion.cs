using System;
using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    internal IEnumerable<Symbol> CompletionDeclarations(BlockDeclarationBinder origin)
    {
        var includeLabels = ReferenceEquals(_containingSymbol, origin._containingSymbol);
        if (_locals.Count == 0 && _localTypes.Count == 0 && _functions.Count == 0 &&
            (!includeLabels || _labelsByName.Count == 0))
            return Array.Empty<Symbol>();

        return EnumerateDeclarations(includeLabels);
    }

    private IEnumerable<Symbol> EnumerateDeclarations(bool includeLabels)
    {
        foreach (var local in _locals.Values)
            yield return local.Symbol;

        foreach (var type in _localTypes.Values)
            yield return type.Symbol;

        foreach (var overloads in _functions.Values)
            foreach (var function in overloads)
                yield return function;

        if (includeLabels)
            foreach (var label in _labelsByName.Values)
                yield return label.Symbol;
    }
}
