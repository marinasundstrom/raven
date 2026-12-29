using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    private int _semanticQueryScopeDepth;

    public override BoundNode GetOrBind(SyntaxNode node)
    {
        using var scope = EnterExecutionScope();
        if (node is not ArrowExpressionClauseSyntax arrow)
            return base.GetOrBind(node);

        if (TryGetCachedBoundNode(arrow) is BoundNode cached)
            return cached;

        var body = arrow.Expression;
        var expression = BindWithReturnContext(body, allowReturn: true, allowReturnInBlockExpressionsOnly: false);
        if (GetContainingReturnTargetType() is { } target &&
            target.SpecialType is not SpecialType.System_Unit and not SpecialType.System_Void &&
            ReportStructUnionReturnMayBeDefault(target, expression, body))
        {
            expression = new BoundErrorExpression(target, null, BoundExpressionReason.OtherError);
        }

        var bound = expression switch
        {
            BoundBlockExpression block => new BoundBlockStatement(block.Statements, block.LocalsToDispose),
            _ => new BoundBlockStatement([new BoundExpressionStatement(expression)])
        };
        CacheBoundNode(arrow, bound);
        return bound;
    }

    public override BoundNode GetOrBindForSemanticQuery(SyntaxNode node)
    {
        using var scope = EnterSemanticQueryScope();
        return GetOrBind(node);
    }

    protected override IDisposable EnterInitializerQuery() => EnterSemanticQueryScope();

    private IDisposable EnterNestedBinderExecutionScope(BlockBinder binder)
        => _semanticQueryScopeDepth > 0
            ? binder.EnterSemanticQueryScope()
            : binder.EnterExecutionScope();

    private IDisposable EnterSemanticQueryScope()
    {
        Monitor.Enter(_executionGate);
        try
        {
            return new SemanticQueryScope(this);
        }
        catch
        {
            Monitor.Exit(_executionGate);
            throw;
        }
    }

    private sealed class SemanticQueryScope : IDisposable
    {
        private readonly BlockBinder _binder;
        private readonly IDisposable _diagnosticsScope;
        private readonly KeyValuePair<string, (LocalSymbol Symbol, int Depth)>[] _locals;
        private readonly (LocalSymbol Local, int Depth)[] _localsToDispose;
        private readonly Dictionary<SyntaxReferenceKey, int> _statementDeclarationProgress;
        private readonly Symbol[] _narrowed;
        private readonly int _scopeDepth;
        private readonly SyntaxKind _keyword;
        private bool _disposed;

        public SemanticQueryScope(BlockBinder binder)
        {
            _binder = binder;
            // Only restoration enumerates these snapshots. Empty arrays are shared.
            _locals = binder._locals.ToArray();
            _localsToDispose = binder._localsToDispose.ToArray();
            _statementDeclarationProgress = binder._statementDeclarationProgress.CreateSnapshot();
            _narrowed = binder._isNotNullNarrowedSymbols.ToArray();
            _scopeDepth = binder._scopeDepth;
            _keyword = binder._ambientPatternDeclarationBindingKeyword;
            _diagnosticsScope = binder.Diagnostics.CreateNonReportingScope();
            binder._semanticQueryScopeDepth++;
        }

        public void Dispose()
        {
            if (_disposed)
                return;

            _disposed = true;
            try
            {
                _diagnosticsScope.Dispose();
                _binder._locals.Clear();
                foreach (var entry in _locals)
                    _binder._locals[entry.Key] = entry.Value;

                _binder._localsToDispose.Clear();
                _binder._localsToDispose.AddRange(_localsToDispose);
                _binder._statementDeclarationProgress.Restore(_statementDeclarationProgress);
                _binder._isNotNullNarrowedSymbols.Clear();
                foreach (var symbol in _narrowed)
                    _binder._isNotNullNarrowedSymbols.Add(symbol);

                _binder._scopeDepth = _scopeDepth;
                _binder._ambientPatternDeclarationBindingKeyword = _keyword;
            }
            finally
            {
                _binder._semanticQueryScopeDepth--;
                Monitor.Exit(_binder._executionGate);
            }
        }
    }
}
