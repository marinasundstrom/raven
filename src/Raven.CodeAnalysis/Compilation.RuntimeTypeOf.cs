using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly Dictionary<TypeSymbol, ImmutableArray<Symbol>> _functionContractMembers =
        new(ReferenceEqualityComparer.Instance);

    internal RuntimeTypeOfBinding? ResolveRuntimeTypeOfContract()
        => _target.RuntimeContract.ResolveTypeOf(this);

    internal ImmutableArray<Symbol> GetFunctionContractMembers(TypeSymbol owner)
    {
        if (!UsesStructuralFunctions || !SemanticFacts.SatisfiesFunctionTypeConstraint(owner))
            return [];

        lock (_functionContractMembers)
        {
            if (_functionContractMembers.TryGetValue(owner, out var cached))
                return cached;
        }

        // Metadata lookup can reenter declaration binding. Keep it outside the lock and retry misses.
        if (_target.RuntimeContract.ResolveFunctionInfo(this) is not { } binding)
            return [];

        lock (_functionContractMembers)
        {
            if (!_functionContractMembers.TryGetValue(owner, out var members))
            {
                members = [new StructuralFunctionPropertySymbol(owner, binding)];
                _functionContractMembers.Add(owner, members);
            }

            return members;
        }
    }
}
