using System;
using System.Collections.Concurrent;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

/// <summary>Publishes one binding result per declaration, including absent symbols.</summary>
internal sealed class SymbolFactory
{
    private readonly ConcurrentDictionary<DeclKey, Lazy<Symbol?>> _cache = new();

    public Symbol? GetOrCreate(DeclKey key, Binder binder, SyntaxNode node)
        => _cache.GetOrAdd(key, static (_, state) =>
            new Lazy<Symbol?>(() => state.Binder.BindDeclaredSymbol(state.Node)),
            (Binder: binder, Node: node)).Value;
}
