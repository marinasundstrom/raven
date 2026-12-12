using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    // Rebinding can introduce several method keys for one emitted type.
    private sealed class StateMachineCache<T>
    {
        internal readonly Dictionary<MethodSymbol, T> ByMethod = new(SymbolEqualityComparer.Default);
        internal readonly List<T> Machines = [];
        internal int NextOrdinal;
    }

    private static bool SharesDeclaration(MethodSymbol candidate, SyntaxReference declaration)
    {
        foreach (var reference in candidate.DeclaringSyntaxReferences)
        {
            if (reference.SyntaxTree == declaration.SyntaxTree && reference.Span == declaration.Span)
                return true;
        }

        return false;
    }

    private StateMachineCache<SynthesizedAsyncStateMachineTypeSymbol>? _synthesizedAsyncStateMachines;

    internal IEnumerable<SynthesizedAsyncStateMachineTypeSymbol> GetSynthesizedAsyncStateMachineTypes()
        => _synthesizedAsyncStateMachines?.Machines is { } machines ? machines : [];

    internal SynthesizedAsyncStateMachineTypeSymbol CreateAsyncStateMachine(
        StateMachineServices services,
        MethodSymbol method,
        TypeSymbol? selfType = null)
    {
        var cache = _synthesizedAsyncStateMachines ??= new();
        if (cache.ByMethod.TryGetValue(method, out var existing))
            return existing;

        foreach (var candidate in cache.Machines)
        {
            if (SymbolEqualityComparer.Default.Equals(candidate.AsyncMethod, method))
            {
                cache.ByMethod[method] = candidate;
                return candidate;
            }
        }

        var references = method.DeclaringSyntaxReferences;
        if (!references.IsDefaultOrEmpty)
        {
            foreach (var candidate in cache.Machines)
            {
                if (SharesDeclaration(candidate.AsyncMethod, references[0]))
                {
                    cache.ByMethod[method] = candidate;
                    return candidate;
                }
            }
        }

        var name = $"<>c__AsyncStateMachine{cache.NextOrdinal++}";
        var machine = new SynthesizedAsyncStateMachineTypeSymbol(services, method, name, selfType);
        cache.ByMethod[method] = machine;
        cache.Machines.Add(machine);
        return machine;
    }

    private StateMachineCache<SynthesizedIteratorTypeSymbol>? _synthesizedIterators;

    internal IEnumerable<SynthesizedIteratorTypeSymbol> GetSynthesizedIteratorTypes()
        => _synthesizedIterators?.Machines is { } machines ? machines : [];

    internal SynthesizedIteratorTypeSymbol CreateIteratorStateMachine(
        StateMachineServices services,
        MethodSymbol method,
        IteratorMethodKind iteratorKind,
        TypeSymbol elementType,
        TypeSymbol? selfType = null)
    {
        var cache = _synthesizedIterators ??= new();
        if (cache.ByMethod.TryGetValue(method, out var existing) && HasCompatibleIteratorSelfType(existing, selfType))
            return existing;

        foreach (var candidate in cache.Machines)
        {
            if (SymbolEqualityComparer.Default.Equals(candidate.IteratorMethod, method) && HasCompatibleIteratorSelfType(candidate, selfType))
            {
                cache.ByMethod[method] = candidate;
                return candidate;
            }
        }

        var references = method.DeclaringSyntaxReferences;
        if (!references.IsDefaultOrEmpty)
        {
            foreach (var candidate in cache.Machines)
            {
                if (SharesDeclaration(candidate.IteratorMethod, references[0]) && HasCompatibleIteratorSelfType(candidate, selfType))
                {
                    cache.ByMethod[method] = candidate;
                    return candidate;
                }
            }
        }

        var name = $"<>c__Iterator{cache.NextOrdinal++}";
        var machine = new SynthesizedIteratorTypeSymbol(services, method, name, iteratorKind, elementType, selfType);
        cache.ByMethod[method] = machine;
        cache.Machines.Add(machine);
        return machine;
    }

    private static bool HasCompatibleIteratorSelfType(SynthesizedIteratorTypeSymbol iterator, TypeSymbol? selfType)
        => selfType is null ||
           iterator.ThisField is null ||
           SymbolEqualityComparer.Default.Equals(iterator.ThisField.Type, selfType);
}
