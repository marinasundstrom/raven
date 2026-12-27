using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class InterfaceSlotEmission
{
    internal static void Prepare(TypeGenerator host)
    {
        if (host.TypeSymbol is not NamedTypeSymbol { TypeKind: TypeKind.Class, BaseType: { } parent } named ||
            named.Interfaces.IsDefaultOrEmpty || host.GetDispatch(named) is not { } dispatch)
            return;

        var inherited = parent.AllInterfaces;
        // Slots are grouped by contract. Check the base interface list once per group.
        NamedTypeSymbol? previous = null;
        var alreadyImplemented = false;
        foreach (var slot in dispatch.Slots)
        {
            var method = slot.Contract;
            if (slot.Implementation is not null || method.IsStatic || method.IsFinal ||
                method.DeclaredAccessibility != Accessibility.Public)
                continue;

            var owner = method.ContainingType;
            if (!ReferenceEquals(previous, owner))
            {
                previous = owner;
                alreadyImplemented = owner is not null && inherited.Contains(owner, SymbolEqualityComparer.Default);
            }

            if (!alreadyImplemented)
                RegisterInheritedSlot(host, parent, method);
        }
    }

    private static void RegisterInheritedSlot(TypeGenerator host, NamedTypeSymbol parent, MethodSymbol contract)
    {
        for (var current = parent; current is not null; current = current.BaseType)
        {
            foreach (var member in current.GetMembers(contract.Name))
            {
                if (member is not MethodSymbol { DeclaredAccessibility: Accessibility.Public } candidate ||
                    !InterfaceDispatchPlan.Matches(candidate, contract))
                    continue;

                if (!candidate.IsVirtual && !candidate.IsOverride && !candidate.IsAbstract &&
                    candidate.OriginalDefinition is MethodSymbol definition)
                {
                    if (current.OriginalDefinition is SourceNamedTypeSymbol)
                    {
                        host.CodeGen.GetOrCreateTypeGenerator(current).AddInheritedSlot(definition);
                    }
                    else
                    {
                        // An imported method cannot gain a virtual slot in its defining assembly.
                        host.AddInterfaceForwarder(new InterfaceForwarder(contract, candidate));
                    }
                }

                return;
            }
        }
    }

    internal static bool Implements(TypeGenerator host, MethodSymbol method, HashSet<MethodSymbol>? inherited)
    {
        if (host.TypeSymbol is not NamedTypeSymbol named || named.TypeKind == TypeKind.Interface)
            return false;

        if (inherited?.Contains(method) == true)
            return true;

        if (named is SourceUnionSymbol &&
            method.MethodKind == MethodKind.PropertyGet &&
            string.Equals(method.Name, "get_Value", StringComparison.Ordinal))
        {
            return true;
        }

        return host.GetDispatch(named)?.Implements(method) == true;
    }
}
