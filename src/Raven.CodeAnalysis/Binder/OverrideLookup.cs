using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

// Walk one member name from the most-derived type to its bases.
internal struct OverrideLookup
{
    private HashSet<Symbol>? _overridden;
    private List<MethodSymbol>? _overrides;

    public bool TryInclude(MethodSymbol method)
    {
        if (_overridden?.Contains(method.OriginalDefinition) == true)
            return false;

        if (_overrides is not null)
        {
            foreach (var derived in _overrides)
                if (OverridesInheritedSignature(derived, method))
                    return false;
        }

        if (method.IsOverride)
            (_overrides ??= []).Add(method);

        for (var replaced = (method.OriginalDefinition as SourceMethodSymbol)?.OverriddenMethod;
             replaced is not null;
             replaced = (replaced.OriginalDefinition as SourceMethodSymbol)?.OverriddenMethod)
        {
            _overridden ??= new HashSet<Symbol>(SymbolEqualityComparer.Default);
            _overridden.Add(replaced.OriginalDefinition);
        }
        return true;
    }

    private static bool OverridesInheritedSignature(MethodSymbol derived, MethodSymbol inherited)
    {
        // Imported overrides do not expose SourceMethodSymbol's override link. Match
        // their inherited virtual slot in the derived method's generic context.
        if (!(inherited.IsVirtual || inherited.IsOverride || inherited.IsAbstract) ||
            derived.IsStatic != inherited.IsStatic || derived.Arity != inherited.Arity ||
            derived.Parameters.Length != inherited.Parameters.Length ||
            SymbolEqualityComparer.Default.Equals(derived.ContainingType, inherited.ContainingType))
            return false;

        var signature = inherited.Arity == 0
            ? inherited
            : inherited.Construct(derived.TypeParameters.Cast<TypeSymbol>().ToArray());
        return OverloadSignatureComparison.HaveEquivalentParameterTypes(
            derived.Parameters, signature.Parameters, SymbolEqualityComparer.IgnoringNullability);
    }
}
