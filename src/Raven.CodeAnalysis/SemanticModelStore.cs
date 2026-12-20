using System.Collections.Concurrent;
using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class SemanticModelStore<TModel>(SyntaxTree[] trees, Func<SyntaxTree, TModel> create)
    where TModel : class
{
    private readonly ConcurrentDictionary<SyntaxTree, TModel> _source = new();
    private readonly ConcurrentDictionary<SyntaxTree, TModel> _generated = new();
    private readonly object _gate = new();
    private ICollection<TModel>? _orderedSourceModels;
    private bool _initializing;

    internal ICollection<TModel> SourceModels => Volatile.Read(ref _orderedSourceModels) ?? _source.Values;
    internal ICollection<TModel> GeneratedModels => _generated.Values;

    internal TModel? GetSource(SyntaxTree tree) => _source.TryGetValue(tree, out var model) ? model : null;

    internal TModel? GetExisting(SyntaxTree tree)
        => _source.TryGetValue(tree, out var model) || _generated.TryGetValue(tree, out model) ? model : null;

    internal TModel? GetOrCreate(SyntaxTree tree)
    {
        if (GetExisting(tree) is { } existing)
            return existing;
        if (!trees.Contains(tree))
            return null;

        lock (_gate)
            return _source.GetOrAdd(tree, create);
    }

    internal TModel? CreateTransient(SyntaxTree tree)
    {
        if (_generated.TryGetValue(tree, out var generated))
            return generated;

        return trees.Contains(tree) ? create(tree) : null;
    }

    internal void RegisterGenerated(SyntaxTree tree, TModel model)
    {
        if (!trees.Contains(tree))
            _generated[tree] = model;
    }

    internal void EnsureCreated(CompilerSetupInstrumentation setup)
    {
        setup.RecordEnsureSemanticModelsCreatedCall();
        if (Volatile.Read(ref _orderedSourceModels) is not null)
            return;

        lock (_gate)
        {
            // Other threads wait on the lock. A recursive request must not restart the pass.
            if (_orderedSourceModels is not null || _initializing)
                return;

            _initializing = true;
            try
            {
                // Declaration passes must see compilation order even after out-of-order queries.
                var ordered = new List<TModel>(trees.Length);
                var seen = new HashSet<SyntaxTree>();
                foreach (var tree in trees)
                {
                    if (!seen.Add(tree))
                        continue;

                    if (!_source.TryGetValue(tree, out var model))
                    {
                        setup.RecordSemanticModelCreated();
                        _source[tree] = model = create(tree);
                    }

                    ordered.Add(model);
                }

                Volatile.Write(ref _orderedSourceModels, ordered.AsReadOnly());
            }
            finally
            {
                _initializing = false;
            }
        }
    }

    internal SyntaxTree? FindProjection(SyntaxTree authored, int position, SyntaxTree[] macroTrees)
    {
        var preferMacro = LocalMacroSyntaxClassifier.IsLocalMacroPosition(authored, position);
        var partition = LocalMacroSyntaxClassifier.Partition(authored);
        var projected = preferMacro
            ? partition.MacroTree ?? partition.ConsumerTree
            : partition.ConsumerTree ?? partition.MacroTree;
        if (projected?.GetText()?.ToString() is not { } text)
            return null;

        var first = preferMacro ? macroTrees : trees;
        var second = preferMacro ? trees : macroTrees;
        if (!string.IsNullOrWhiteSpace(authored.FilePath))
        {
            var match = Find(first, text, authored.FilePath) ?? Find(second, text, authored.FilePath);
            if (match is not null)
                return match;
        }

        return Find(first, text, null) ?? Find(second, text, null);
    }

    private static SyntaxTree? Find(SyntaxTree[] candidates, string text, string? path)
    {
        foreach (var tree in candidates)
        {
            if (path is not null && !string.Equals(tree.FilePath, path, StringComparison.OrdinalIgnoreCase))
                continue;
            if (string.Equals(tree.GetText()?.ToString(), text, StringComparison.Ordinal))
                return tree;
        }

        return null;
    }
}
