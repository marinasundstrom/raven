using System;
using System.Collections.Concurrent;

namespace Raven.CodeAnalysis;

internal interface SynthesizedMethodBodyServices
{
    BoundBlockStatement? CreateBody(MethodSymbol method);

    BoundBlockStatement LowerBody(MethodSymbol method, BoundBlockStatement original);
}

public partial class Compilation
{
    private readonly ConcurrentDictionary<MethodSymbol, BoundBlockStatement> _synthesizedMethodBodies =
        new(SymbolEqualityComparer.Default);
    private readonly ConcurrentDictionary<MethodSymbol, BoundBlockStatement> _loweredSynthesizedMethodBodies =
        new(SymbolEqualityComparer.Default);

    internal BoundBlockStatement? GetSynthesizedMethodBody(
        SynthesizedMethodBodyServices services, MethodSymbol? method, BoundTreeView view)
    {
        if (view is not (BoundTreeView.Original or BoundTreeView.Lowered))
            throw new ArgumentOutOfRangeException(nameof(view));

        if (method is null)
            return null;

        if (view == BoundTreeView.Lowered && _loweredSynthesizedMethodBodies.TryGetValue(method, out var lowered))
            return lowered;

        if (!_synthesizedMethodBodies.TryGetValue(method, out var original))
        {
            var created = services.CreateBody(method);
            if (created is null)
                return null;

            // Concurrent readers must lower the same published original.
            original = _synthesizedMethodBodies.GetOrAdd(method, created);
        }

        if (view == BoundTreeView.Original)
            return original;

        return _loweredSynthesizedMethodBodies.GetOrAdd(method, services.LowerBody(method, original));
    }
}
