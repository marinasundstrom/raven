using System.Collections.Concurrent;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private readonly SemanticInfoCache _semanticInfo = new();

    private readonly record struct SyntaxNodeMapKey(SyntaxTree? SyntaxTree, TextSpan Span, SyntaxKind Kind);

    private static SyntaxNodeMapKey GetSyntaxNodeMapKey(SyntaxNode node) => new(node.SyntaxTree, node.Span, node.Kind);

    internal sealed class SemanticInfoCache
    {
        private readonly record struct SymbolEntry(SymbolInfo Info, bool NonReporting);
        private readonly record struct TypeEntry(TypeInfo Info, bool NonReporting);

        private readonly ConcurrentDictionary<SyntaxNode, SymbolEntry> _symbols = new();
        private readonly ConcurrentDictionary<SyntaxNode, TypeEntry> _types = new();
        private readonly ConcurrentDictionary<SyntaxNodeMapKey, TypeEntry> _typesByKey = new();

        internal bool IsSymbolNonReporting(SyntaxNode node) => _symbols.TryGetValue(node, out var entry) && entry.NonReporting;

        internal bool TryGetSymbol(SyntaxNode node, bool collectingDiagnostics, out SymbolInfo info)
        {
            if (_symbols.TryGetValue(node, out var entry) && !(collectingDiagnostics && entry.NonReporting))
            {
                info = entry.Info;
                return true;
            }

            info = default;
            return false;
        }

        internal bool TryGetType(SyntaxNode node, bool collectingDiagnostics, [NotNullWhen(true)] out TypeInfo? info)
        {
            if ((_types.TryGetValue(node, out var entry) || _typesByKey.TryGetValue(GetSyntaxNodeMapKey(node), out entry)) &&
                !(collectingDiagnostics && entry.NonReporting))
            {
                info = entry.Info;
                return true;
            }

            info = null;
            return false;
        }

        internal void StoreSymbol(SyntaxNode node, SymbolInfo info, bool nonReporting)
            => _symbols[node] = new SymbolEntry(info, nonReporting);

        internal void StoreType(SyntaxNode node, TypeInfo info, bool nonReporting)
        {
            var entry = new TypeEntry(info, nonReporting);
            _types[node] = entry;
            _typesByKey[GetSyntaxNodeMapKey(node)] = entry;
        }

        internal void Remove(SyntaxNode node)
        {
            _symbols.TryRemove(node, out _);
            _types.TryRemove(node, out _);
            _typesByKey.TryRemove(GetSyntaxNodeMapKey(node), out _);
        }
    }

    private bool TryGetSymbolMapping(SyntaxNode node, out SymbolInfo info)
        => _semanticInfo.TryGetSymbol(node, _isCollectingDiagnostics, out info);

    private bool TryGetCachedTypeInfo(SyntaxNode node, [NotNullWhen(true)] out TypeInfo? info)
        => _semanticInfo.TryGetType(node, _isCollectingDiagnostics, out info);

    private void StoreSymbolMapping(SyntaxNode node, SymbolInfo info, bool nonReporting = false)
        => _semanticInfo.StoreSymbol(node, info, nonReporting || !IsCollectingDiagnostics);

    private void StoreTypeMapping(SyntaxNode node, TypeInfo info, bool nonReporting = false)
        => _semanticInfo.StoreType(node, info, nonReporting || !IsCollectingDiagnostics);

    private void RemoveCachedSymbolMapping(SyntaxNode node) => _semanticInfo.Remove(node);

    internal BoundNode CacheBoundNodeCore(SyntaxNode node, BoundNode bound, TypeSymbol? targetType, bool nonReporting)
    {
        var selected = _boundNodes.Store(node, bound, targetType, nonReporting);
        var info = selected.Bound switch
        {
            BoundExpression expression => expression.GetSymbolInfo(),
            BoundStatement statement => statement.GetSymbolInfo(),
            _ => default
        };

        if (info.Symbol is not null || !info.CandidateSymbols.IsDefaultOrEmpty)
            _semanticInfo.StoreSymbol(node, info, selected.NonReporting);

        return selected.Bound;
    }
}
