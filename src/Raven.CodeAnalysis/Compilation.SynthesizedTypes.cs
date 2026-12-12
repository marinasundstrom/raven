using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal NamedTypeSymbol GetMethodReferenceDelegate(MethodSymbol methodSymbol)
        => GetMethodReferenceDelegate(this, methodSymbol);

    internal SynthesizedAsyncStateMachineTypeSymbol CreateAsyncStateMachine(
        MethodSymbol method,
        TypeSymbol? selfType = null)
        => CreateAsyncStateMachine(this, method, selfType);

    internal SynthesizedIteratorTypeSymbol CreateIteratorStateMachine(
        MethodSymbol method,
        IteratorMethodKind iteratorKind,
        TypeSymbol elementType,
        TypeSymbol? selfType = null)
        => CreateIteratorStateMachine(this, method, iteratorKind, elementType, selfType);
}
