using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal readonly record struct InterfaceDispatchSlot(MethodSymbol Contract, MethodSymbol? Implementation);

internal sealed class InterfaceDispatchPlan(ImmutableArray<InterfaceDispatchSlot> slots, HashSet<MethodSymbol> implementations)
{
    internal ImmutableArray<InterfaceDispatchSlot> Slots => slots;

    internal bool Implements(MethodSymbol method) => implementations.Contains(method);

    internal static ImmutableArray<NamedTypeSymbol> Collect(NamedTypeSymbol type, RuntimeSelfTypeServices? runtime)
    {
        var direct = type.Interfaces;
        var all = type.AllInterfaces;
        if (direct.IsDefaultOrEmpty && all.IsDefaultOrEmpty)
            return [];

        var seen = new HashSet<NamedTypeSymbol>(SymbolEqualityComparer.Default);
        var ordered = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        foreach (var contract in direct)
            Visit(contract, seen, ordered);
        if (!all.IsDefaultOrEmpty)
        {
            foreach (var contract in all)
                Visit(contract, seen, ordered);
        }

        if (runtime is null)
            return ordered.ToImmutable();

        // Distinct contracts can project to the same interface after Self substitution.
        seen.Clear();
        var count = 0;
        for (var i = 0; i < ordered.Count; i++)
        {
            var projected = (NamedTypeSymbol)RuntimeSelfTypes.Substitute(runtime, ordered[i], type);
            if (seen.Add(projected))
                ordered[count++] = projected;
        }
        ordered.Count = count;
        return ordered.ToImmutable();
    }

    private static void Visit(NamedTypeSymbol contract, HashSet<NamedTypeSymbol> seen, ImmutableArray<NamedTypeSymbol>.Builder ordered)
    {
        if (!seen.Add(contract))
            return;

        ordered.Add(contract);
        foreach (var parent in contract.Interfaces)
            Visit(parent, seen, ordered);
    }

    internal static InterfaceDispatchPlan Create(NamedTypeSymbol type, ImmutableArray<NamedTypeSymbol> interfaces)
    {
        var explicitMethods = new List<MethodSymbol>();
        var byName = new Dictionary<string, List<MethodSymbol>>(StringComparer.Ordinal);
        var methods = new List<MethodSymbol>();
        var seen = new HashSet<MethodSymbol>(ReferenceEqualityComparer.Instance);
        CollectMethods(type, methods, seen);
        foreach (var method in methods)
        {
            if (!method.ExplicitInterfaceImplementations.IsDefaultOrEmpty)
                explicitMethods.Add(method);
            else if (method.DeclaredAccessibility == Accessibility.Public)
            {
                if (!byName.TryGetValue(method.Name, out var overloads))
                    byName.Add(method.Name, overloads = []);
                overloads.Add(method);
            }
        }

        var result = ImmutableArray.CreateBuilder<InterfaceDispatchSlot>();
        var selected = new HashSet<MethodSymbol>(ReferenceEqualityComparer.Instance);
        var contracts = new HashSet<MethodSymbol>(SymbolEqualityComparer.Default);
        foreach (var contract in interfaces)
        {
            methods.Clear();
            contracts.Clear();
            CollectMethods(contract, methods, contracts);
            foreach (var member in methods)
            {
                var implementation = Find(member, explicitMethods, byName);
                result.Add(new InterfaceDispatchSlot(member, implementation));
                if (implementation is not null)
                    selected.Add(implementation);
            }
        }

        return new InterfaceDispatchPlan(result.ToImmutable(), selected);
    }

    private static void CollectMethods(NamedTypeSymbol type, List<MethodSymbol> methods, HashSet<MethodSymbol> seen)
    {
        foreach (var member in type.GetMembers())
        {
            switch (member)
            {
                case MethodSymbol method:
                    Add(method, methods, seen);
                    break;
                case PropertySymbol property:
                    Add(property.GetMethod, methods, seen);
                    Add(property.SetMethod, methods, seen);
                    break;
                case EventSymbol ev:
                    Add(ev.AddMethod, methods, seen);
                    Add(ev.RemoveMethod, methods, seen);
                    break;
            }
        }
    }

    private static void Add(MethodSymbol? method, List<MethodSymbol> methods, HashSet<MethodSymbol> seen)
    {
        if (method is not null && seen.Add(method))
            methods.Add(method);
    }

    private static MethodSymbol? Find(MethodSymbol contract, List<MethodSymbol> explicitMethods,
        Dictionary<string, List<MethodSymbol>> byName)
    {
        foreach (var candidate in explicitMethods)
        {
            foreach (var implemented in candidate.ExplicitInterfaceImplementations)
            {
                if (SymbolEqualityComparer.Default.Equals(implemented, contract) ||
                    (SymbolEqualityComparer.Default.Equals(implemented.OriginalDefinition ?? implemented, contract.OriginalDefinition ?? contract) &&
                     SymbolEqualityComparer.Default.Equals(implemented.ContainingType, contract.ContainingType)))
                    return candidate;
            }
        }

        if (!contract.IsFinal && contract.DeclaredAccessibility == Accessibility.Public &&
            byName.TryGetValue(contract.Name, out var candidates))
        {
            foreach (var candidate in candidates)
            {
                if (Matches(candidate, contract))
                    return candidate;
            }
        }

        return null;
    }

    internal static bool Matches(MethodSymbol candidate, MethodSymbol contract)
    {
        if (candidate.Name != contract.Name || candidate.Arity != contract.Arity || candidate.IsStatic != contract.IsStatic ||
            candidate.Parameters.Length != contract.Parameters.Length)
            return false;

        // Compare method parameters by ordinal across different owners.
        if (contract.Arity > 0)
        {
            var arguments = new TypeSymbol[candidate.Arity];
            for (var i = 0; i < arguments.Length; i++)
                arguments[i] = candidate.TypeParameters[i];
            contract = contract.Construct(arguments);
        }

        var left = Strip(candidate.ReturnType);
        var right = Strip(contract.ReturnType);
        if (!SymbolEqualityComparer.Default.Equals(left, right) &&
            !(left.SpecialType == SpecialType.System_Unit && right.SpecialType == SpecialType.System_Void) &&
            !(left.SpecialType == SpecialType.System_Void && right.SpecialType == SpecialType.System_Unit))
            return false;

        var parameters = candidate.Parameters;
        var required = contract.Parameters;
        for (var i = 0; i < parameters.Length; i++)
        {
            if (parameters[i].RefKind != required[i].RefKind ||
                !SymbolEqualityComparer.Default.Equals(Strip(parameters[i].Type), Strip(required[i].Type)))
                return false;
        }

        return true;
    }

    private static TypeSymbol Strip(TypeSymbol type)
    {
        while (type is NullableTypeSymbol { AbiProjection: NullableAbiProjection.AnnotatedUnderlyingType } nullable)
            type = nullable.UnderlyingType;
        return type;
    }
}
