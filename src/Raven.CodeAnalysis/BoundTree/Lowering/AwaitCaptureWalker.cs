using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class AwaitCaptureWalker : BoundTreeWalker
{
    private readonly Stack<Scope> _scopes = new();
    private readonly ImmutableDictionary<LocalSymbol, bool>.Builder _hoisted =
        ImmutableDictionary.CreateBuilder<LocalSymbol, bool>(ReferenceEqualityComparer.Instance);
    private readonly List<LocalSymbol> _declarationOrder = new();
    private readonly HashSet<LocalSymbol> _declaredLocals = new(ReferenceEqualityComparer.Instance);

    private readonly AsyncDisposalScopes? _disposals;

    private AwaitCaptureWalker(AsyncDisposalScopes? disposals) => _disposals = disposals;

    internal static ImmutableDictionary<LocalSymbol, bool> Analyze(BoundNode body) => Analyze(body, out _);

    internal static ImmutableDictionary<LocalSymbol, bool> Analyze(BoundNode body, out ImmutableArray<LocalSymbol> declarationOrder,
        AsyncDisposalScopes? disposals = null)
    {
        ArgumentNullException.ThrowIfNull(body);
        var walker = new AwaitCaptureWalker(disposals);
        walker.Visit(body);
        var order = ImmutableArray.CreateBuilder<LocalSymbol>(walker._hoisted.Count);
        foreach (var local in walker._declarationOrder)
        {
            if (walker._hoisted.ContainsKey(local))
                order.Add(local);
        }

        declarationOrder = order.MoveToImmutable();
        return walker._hoisted.ToImmutable();
    }

    public override void VisitBlockStatement(BoundBlockStatement node)
    {
        _scopes.Push(new Scope(node.LocalsToDispose));
        _disposals?.Enter(node.LocalsToDispose);
        base.VisitBlockStatement(node);
        _disposals?.Exit(node.LocalsToDispose);
        _scopes.Pop();
    }

    public override void VisitLabeledStatement(BoundLabeledStatement node)
    {
        _disposals?.Record(node.Label);
        base.VisitLabeledStatement(node);
    }

    public override void VisitBlockExpression(BoundBlockExpression node)
    {
        _scopes.Push(new Scope(node.LocalsToDispose));
        base.VisitBlockExpression(node);
        _scopes.Pop();
    }

    public override void VisitLocalDeclarationStatement(BoundLocalDeclarationStatement node)
    {
        foreach (var declarator in node.Declarators)
        {
            VisitVariableDeclarator(declarator);
            DeclareLocal(declarator.Local, node.IsUsing);
        }
    }

    public override void VisitIfStatement(BoundIfStatement node)
    {
        VisitExpression(node.Condition);
        if (node.Condition is BoundIsPatternExpression test)
        {
            _scopes.Push(new Scope([]));
            DeclarePatternLocals(test.Pattern);
            VisitStatement(node.ThenNode);
            _scopes.Pop();
        }
        else
        {
            VisitStatement(node.ThenNode);
        }

        if (node.ElseNode is { } alternative)
            VisitStatement(alternative);
    }

    public override void VisitWhileStatement(BoundWhileStatement node)
    {
        VisitExpression(node.Condition);
        _scopes.Push(new Scope([]));
        if (node.Condition is BoundIsPatternExpression test)
            DeclarePatternLocals(test.Pattern);
        VisitStatement(node.Body);
        _scopes.Pop();
    }

    public override void VisitConditionalGotoStatement(BoundConditionalGotoStatement node)
    {
        VisitExpression(node.Condition);
        if (node.Condition is BoundIsPatternExpression test)
            DeclarePatternLocals(test.Pattern);
    }

    public override void VisitForStatement(BoundForStatement node)
    {
        VisitExpression(node.Collection);
        if (node.Iteration.Kind == ForIterationKind.Async)
            CaptureCurrentLocals();

        _scopes.Push(new Scope([]));
        if (node.Local is { } local)
            DeclareLocal(local);
        VisitStatement(node.Body);
        _scopes.Pop();
    }

    public override void VisitCatchClause(BoundCatchClause node)
    {
        _scopes.Push(new Scope(node.Block.LocalsToDispose));
        if (node.Local is { } local)
            DeclareLocal(local);
        if (node.Pattern is { } pattern)
            DeclarePatternLocals(pattern);
        if (node.Guard is { } guard)
            VisitExpression(guard);
        _disposals?.Enter(node.Block.LocalsToDispose);
        base.VisitBlockStatement(node.Block);
        _disposals?.Exit(node.Block.LocalsToDispose);
        _scopes.Pop();
    }

    public override void VisitAwaitExpression(BoundAwaitExpression node)
    {
        VisitExpression(node.Expression);
        CaptureCurrentLocals();
    }

    public override void VisitYieldStatement(BoundYieldStatement node)
    {
        base.VisitYieldStatement(node);
        if (node.Iteration?.Kind == ForIterationKind.Async)
            CaptureCurrentLocals();
    }

    public override void VisitYieldExpression(BoundYieldExpression node)
    {
        base.VisitYieldExpression(node);
        if (node.Iteration?.Kind == ForIterationKind.Async)
            CaptureCurrentLocals();
    }

    public override void VisitFunctionExpression(BoundFunctionExpression node) { }
    public override void VisitFunctionStatement(BoundFunctionStatement node) { }

    private void DeclareLocal(LocalSymbol local, bool isUsing = false)
    {
        if (_declaredLocals.Add(local))
            _declarationOrder.Add(local);

        if (_scopes.Count == 0)
            _scopes.Push(new Scope([]));

        _scopes.Peek().Declare(local, isUsing);
    }

    private void DeclarePatternLocals(BoundPattern pattern)
    {
        foreach (var designator in pattern.GetDesignators())
        {
            if (designator is not BoundSingleVariableDesignator single)
                continue;

            var local = single.Local;
            DeclareLocal(local);
            // A let-else binding outlives the synthetic block that tests it.
            foreach (var reference in local.DeclaringSyntaxReferences)
            {
                if (reference.GetSyntax().AncestorsAndSelf().OfType<StatementSyntax>().FirstOrDefault()
                    is PatternDeclarationAssignmentStatementSyntax { ElseClause: not null })
                {
                    Merge(local, false);
                    break;
                }
            }
        }
    }

    private void CaptureCurrentLocals()
    {
        foreach (var scope in _scopes)
        {
            foreach (var pair in scope.Pending)
                Merge(pair.Key, pair.Value);

            // Hoisting is permanent. Only later declarations need another visit.
            scope.Pending.Clear();
        }
    }

    private void Merge(LocalSymbol local, bool requiresDispose)
    {
        if (requiresDispose || !_hoisted.ContainsKey(local))
            _hoisted[local] = requiresDispose;
    }

    private sealed class Scope(ImmutableArray<LocalSymbol> localsToDispose)
    {
        private readonly HashSet<LocalSymbol>? _disposables = localsToDispose.IsDefaultOrEmpty
            ? null : new(localsToDispose, ReferenceEqualityComparer.Instance);

        internal Dictionary<LocalSymbol, bool> Pending { get; } = new(ReferenceEqualityComparer.Instance);

        internal void Declare(LocalSymbol local, bool isUsing) =>
            Pending[local] = isUsing || _disposables?.Contains(local) == true;
    }
}

// Capture and rewriting share the same stack discipline. Labels in an unchanged
// scope share one snapshot, independent of how many branches target them.
internal sealed class AsyncDisposalScopes
{
    private readonly Dictionary<LabelSymbol, ImmutableArray<LocalSymbol>> _labels = new(SymbolEqualityComparer.Default);
    private readonly List<LocalSymbol> _active = new();
    private ImmutableArray<LocalSymbol> _snapshot;

    internal int Count => _active.Count;

    internal LocalSymbol GetLocal(int index) => _active[index];

    internal void Enter(ImmutableArray<LocalSymbol> locals)
    {
        if (locals.IsDefaultOrEmpty)
            return;

        _active.AddRange(locals);
        _snapshot = default;
    }

    internal void Exit(ImmutableArray<LocalSymbol> locals)
    {
        if (locals.IsDefaultOrEmpty)
            return;

        _active.RemoveRange(Count - locals.Length, locals.Length);
        _snapshot = default;
    }

    internal void Record(LabelSymbol label)
    {
        if (_snapshot.IsDefault)
            _snapshot = _active.ToImmutableArray();
        _labels[label] = _snapshot;
    }

    internal int RetainedDepth(LabelSymbol target)
    {
        // A synthesized target outside the source body owns its own cleanup.
        if (Count == 0 || !_labels.TryGetValue(target, out var retained))
            return Count;

        var depth = 0;
        while (depth < Count && depth < retained.Length && ReferenceEquals(_active[depth], retained[depth]))
            depth++;
        return depth;
    }
}
