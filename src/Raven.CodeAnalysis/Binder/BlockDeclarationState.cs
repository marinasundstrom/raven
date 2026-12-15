using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal readonly record struct SyntaxReferenceKey(SyntaxTree SyntaxTree, TextSpan Span)
{
    internal static bool TryCreate(Symbol symbol, SyntaxNode? declaration, out SyntaxReferenceKey key)
    {
        var references = symbol.DeclaringSyntaxReferences;
        if (references.IsDefaultOrEmpty)
        {
            key = default;
            return false;
        }

        var reference = references[0];
        // Source locals can reference the entire declarator or just its identifier.
        if ((declaration ?? reference.GetSyntax()) is VariableDeclaratorSyntax variable &&
            ReferenceEquals(variable.SyntaxTree, reference.SyntaxTree) && variable.Span == reference.Span)
            return TryCreate(variable, out key);

        key = new(reference.SyntaxTree, reference.Span);
        return true;
    }

    internal static bool TryCreate(SyntaxNode node, out SyntaxReferenceKey key)
    {
        if (node.SyntaxTree is not { } tree)
        {
            key = default;
            return false;
        }

        key = new(tree, node is VariableDeclaratorSyntax variable ? variable.Identifier.Span : node.Span);
        return true;
    }
}

internal readonly record struct LexicalScopeKey(SyntaxKind Kind, SyntaxReferenceKey Reference)
{
    internal static LexicalScopeKey Create(SyntaxNode declaration)
    {
        var owner = BlockDeclarationSyntax.GetLexicalScope(declaration);
        return SyntaxReferenceKey.TryCreate(owner, out var key) ? new(owner.Kind, key) : default;
    }

    internal string ToDisplayString() => $"{Kind}@{Reference.Span.Start}:{Reference.Span.Length}";
}

internal sealed class BlockDeclarationState
{
    private readonly record struct Entry(LocalSymbol Local, LexicalScopeKey Scope);

    // Rebinding changes the symbol in a slot, never the identity of its source tree.
    private readonly List<Entry> _entries = new();
    private readonly Dictionary<SyntaxReferenceKey, int> _bySyntax = new();
    private readonly Dictionary<string, List<int>> _byName = new(StringComparer.Ordinal);

    public int Version { get; private set; }

    public ImmutableArray<LocalSymbol> DeclaredLocals
    {
        get
        {
            var locals = ImmutableArray.CreateBuilder<LocalSymbol>(_entries.Count);
            foreach (var entry in _entries)
                locals.Add(entry.Local);
            return locals.MoveToImmutable();
        }
    }

    public void AddDeclaredLocal(LocalSymbol local, SyntaxNode declaringSyntax)
    {
        var hasKey = SyntaxReferenceKey.TryCreate(local, declaringSyntax, out var key);
        if (hasKey && _bySyntax.TryGetValue(key, out var index))
        {
            if (!ReferenceEquals(_entries[index].Local, local))
                ReplaceEntry(index, local, declaringSyntax);
            return;
        }

        var slot = _entries.Count;
        _entries.Add(new Entry(local, LexicalScopeKey.Create(declaringSyntax)));
        if (hasKey)
            _bySyntax[key] = slot;
        AddName(local.Name, slot);
        Version++;
    }

    private void AddName(string name, int slot)
    {
        if (!_byName.TryGetValue(name, out var slots))
            _byName[name] = slots = new List<int>();
        slots.Add(slot);
    }

    private void ReplaceEntry(int index, LocalSymbol local, SyntaxNode declaringSyntax)
    {
        var oldName = _entries[index].Local.Name;
        var name = local.Name;
        var slots = _byName[oldName];
        _entries[index] = new Entry(local, LexicalScopeKey.Create(declaringSyntax));
        if (oldName == name)
        {
            if (slots[^1] != index)
            {
                slots.Remove(index);
                slots.Add(index);
            }
            return;
        }

        slots.Remove(index);
        if (slots.Count == 0)
            _byName.Remove(oldName);
        AddName(name, index);
    }

    private int FindByReference(LocalSymbol local)
    {
        for (var i = 0; i < _entries.Count; i++)
        {
            if (ReferenceEquals(_entries[i].Local, local))
                return i;
        }
        return -1;
    }

    public void ReplaceDeclaredLocal(LocalSymbol oldLocal, LocalSymbol newLocal, SyntaxNode declaringSyntax)
    {
        var hasKey = SyntaxReferenceKey.TryCreate(declaringSyntax, out var key);
        var index = hasKey && _bySyntax.TryGetValue(key, out var slot) ? slot : FindByReference(oldLocal);
        if (index < 0)
        {
            AddDeclaredLocal(newLocal, declaringSyntax);
            return;
        }

        ReplaceEntry(index, newLocal, declaringSyntax);
        if (hasKey)
            _bySyntax[key] = index;
        Version++;
    }

    public LocalSymbol? GetLocal(string name)
        => _byName.TryGetValue(name, out var slots) ? _entries[slots[^1]].Local : null;

    public bool TryGetScope(LocalSymbol local, out LexicalScopeKey scope)
    {
        var index = SyntaxReferenceKey.TryCreate(local, null, out var key) && _bySyntax.TryGetValue(key, out var slot)
            ? slot : FindByReference(local);
        scope = index >= 0 ? _entries[index].Scope : default;
        return index >= 0;
    }

    public bool TryGetDeclaredLocalInSameScope(string name, SyntaxNode declaringSyntax, [NotNullWhen(true)] out LocalSymbol? local)
    {
        if (_byName.TryGetValue(name, out var slots))
        {
            var scope = LexicalScopeKey.Create(declaringSyntax);
            for (var i = slots.Count - 1; i >= 0; i--)
            {
                var entry = _entries[slots[i]];
                if (entry.Scope == scope)
                {
                    local = entry.Local;
                    return true;
                }
            }
        }

        local = null;
        return false;
    }

    public bool TryGetDeclaredLocal(SyntaxNode declaringSyntax, [NotNullWhen(true)] out LocalSymbol? local)
    {
        if (SyntaxReferenceKey.TryCreate(declaringSyntax, out var key) && _bySyntax.TryGetValue(key, out var index))
        {
            local = _entries[index].Local;
            return true;
        }

        local = null;
        return false;
    }
}

internal sealed class StatementDeclarationProgress
{
    private readonly Dictionary<SyntaxReferenceKey, int> _seededThrough = new();

    public int Count => _seededThrough.Count;

    public int GetSeededThrough(SyntaxNode statementParent)
        => SyntaxReferenceKey.TryCreate(statementParent, out var key) && _seededThrough.TryGetValue(key, out var start)
            ? start : -1;

    public void MarkSeededThrough(SyntaxNode statementParent, int statementStart)
    {
        if (SyntaxReferenceKey.TryCreate(statementParent, out var key) &&
            (!_seededThrough.TryGetValue(key, out var existing) || statementStart > existing))
            _seededThrough[key] = statementStart;
    }

    public Dictionary<SyntaxReferenceKey, int> CreateSnapshot() => new(_seededThrough);

    public void Restore(Dictionary<SyntaxReferenceKey, int> snapshot)
    {
        _seededThrough.Clear();
        foreach (var entry in snapshot)
            _seededThrough[entry.Key] = entry.Value;
    }
}
