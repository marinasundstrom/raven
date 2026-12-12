using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly Dictionary<MethodSymbol, SynthesizedAsyncStateMachineTypeSymbol> _synthesizedAsyncStateMachines = new(SymbolEqualityComparer.Default);
    private readonly Dictionary<MethodSymbol, SynthesizedIteratorTypeSymbol> _synthesizedIterators = new(SymbolEqualityComparer.Default);
    private int _synthesizedAsyncStateMachineOrdinal;
    private int _synthesizedIteratorOrdinal;

    internal NamedTypeSymbol GetMethodReferenceDelegate(MethodSymbol methodSymbol)
        => GetMethodReferenceDelegate(this, methodSymbol);

    internal SynthesizedAsyncStateMachineTypeSymbol CreateAsyncStateMachine(
        MethodSymbol method,
        TypeSymbol? selfType = null)
    {
        if (_synthesizedAsyncStateMachines.TryGetValue(method, out var existing))
            return existing;

        existing = _synthesizedAsyncStateMachines.Values
            .FirstOrDefault(machine => SymbolEqualityComparer.Default.Equals(machine.AsyncMethod, method));

        if (existing is not null)
        {
            _synthesizedAsyncStateMachines[method] = existing;
            return existing;
        }

        var syntaxReference = method.DeclaringSyntaxReferences.FirstOrDefault();
        if (syntaxReference is not null)
        {
            existing = _synthesizedAsyncStateMachines.Values
                .FirstOrDefault(machine => machine.AsyncMethod.DeclaringSyntaxReferences
                    .Any(reference => reference.SyntaxTree == syntaxReference.SyntaxTree && reference.Span == syntaxReference.Span));

            if (existing is not null)
            {
                _synthesizedAsyncStateMachines[method] = existing;
                return existing;
            }
        }

        var name = $"<>c__AsyncStateMachine{_synthesizedAsyncStateMachineOrdinal++}";
        var stateMachine = new SynthesizedAsyncStateMachineTypeSymbol(this, method, name, selfType);
        _synthesizedAsyncStateMachines[method] = stateMachine;
        return stateMachine;
    }

    internal IEnumerable<SynthesizedAsyncStateMachineTypeSymbol> GetSynthesizedAsyncStateMachineTypes()
        => _synthesizedAsyncStateMachines.Values;

    internal SynthesizedIteratorTypeSymbol CreateIteratorStateMachine(
        MethodSymbol method,
        IteratorMethodKind iteratorKind,
        TypeSymbol elementType,
        TypeSymbol? selfType = null)
    {
        if (_synthesizedIterators.TryGetValue(method, out var existing) &&
            HasCompatibleIteratorSelfType(existing, selfType))
        {
            return existing;
        }

        existing = _synthesizedIterators.Values
            .FirstOrDefault(machine => SymbolEqualityComparer.Default.Equals(machine.IteratorMethod, method) &&
                                       HasCompatibleIteratorSelfType(machine, selfType));

        if (existing is not null)
        {
            _synthesizedIterators[method] = existing;
            return existing;
        }

        var syntaxReference = method.DeclaringSyntaxReferences.FirstOrDefault();
        if (syntaxReference is not null)
        {
            existing = _synthesizedIterators.Values
                .FirstOrDefault(machine => machine.IteratorMethod.DeclaringSyntaxReferences
                    .Any(reference => reference.SyntaxTree == syntaxReference.SyntaxTree && reference.Span == syntaxReference.Span) &&
                    HasCompatibleIteratorSelfType(machine, selfType));

            if (existing is not null)
            {
                _synthesizedIterators[method] = existing;
                return existing;
            }
        }

        var name = $"<>c__Iterator{_synthesizedIteratorOrdinal++}";
        var stateMachine = new SynthesizedIteratorTypeSymbol(this, method, name, iteratorKind, elementType, selfType);
        _synthesizedIterators[method] = stateMachine;
        return stateMachine;
    }

    internal IEnumerable<SynthesizedIteratorTypeSymbol> GetSynthesizedIteratorTypes()
        => _synthesizedIterators.Values;

    private static bool HasCompatibleIteratorSelfType(SynthesizedIteratorTypeSymbol iterator, TypeSymbol? selfType)
        => selfType is null ||
           iterator.ThisField is null ||
           SymbolEqualityComparer.Default.Equals(iterator.ThisField.Type, selfType);
}
