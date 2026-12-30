using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct AsyncResumePoint(int State, LabelSymbol Label, ImmutableArray<BoundBlockStatement> GuardPath);

internal sealed class AsyncStateDispatch : BoundTreeRewriter
{
    private readonly Dictionary<BoundBlockStatement, LabelSymbol> _entries = new(ReferenceEqualityComparer.Instance);
    private readonly Dictionary<BoundNode, List<BoundStatement>> _branches = new(ReferenceEqualityComparer.Instance);

    internal static void RemapGuards(List<AsyncResumePoint> points,
        IReadOnlyDictionary<BoundBlockStatement, BoundBlockStatement> blocks)
    {
        for (var i = 0; i < points.Count; i++)
        {
            var point = points[i];
            var guards = point.GuardPath;
            if (guards.IsDefaultOrEmpty)
                continue;

            ImmutableArray<BoundBlockStatement>.Builder? changes = null;
            for (var j = 0; j < guards.Length; j++)
            {
                // A placeholder can pass through several rewrites before reaching its final block.
                var current = guards[j];
                while (blocks.TryGetValue(current, out var mapped) && !ReferenceEquals(mapped, current))
                    current = mapped;

                if (!ReferenceEquals(current, guards[j]))
                    (changes ??= guards.ToBuilder())[j] = current;
            }

            if (changes is not null)
                points[i] = new AsyncResumePoint(point.State, point.Label, changes.MoveToImmutable());
        }
    }

    internal static BoundBlockStatement Rewrite(BinaryOperatorServices operators, MethodSymbol owner, FieldSymbol state,
        BoundBlockStatement body, LabelSymbol entry, ImmutableArray<AsyncResumePoint> points, List<BoundStatement> prologue)
    {
        if (!BoundBinaryOperator.TryLookup(operators, SyntaxKind.EqualsEqualsToken, state.Type, state.Type, out var equality))
            throw new InvalidOperationException("Async lowering requires integer equality operator.");

        prologue.Add(Branch(state, equality, -1, entry));
        if (points.IsDefaultOrEmpty)
        {
            prologue.Add(new BoundGotoStatement(entry));
            return body;
        }

        var collector = new Collector(points);
        collector.VisitBlockStatement(body);
        var rewriter = new AsyncStateDispatch();
        // States are allocated in order. Route each branch from the resume label
        // outwards so the prologue never jumps into a protected region.
        foreach (var point in points)
        {
            var location = collector.Locations[point.Label];
            var guards = location.Guards.IsDefaultOrEmpty ? point.GuardPath : location.Guards;
            var target = point.Label;
            if (!guards.IsDefaultOrEmpty)
            {
                for (var i = guards.Length - 1; i >= 0; i--)
                {
                    var guard = guards[i];
                    rewriter.Add(guard, Branch(state, equality, point.State, target));
                    if (!rewriter._entries.TryGetValue(guard, out var label))
                    {
                        label = new LabelSymbolImplementation($"guard{rewriter._entries.Count}", owner,
                            owner.ContainingType, owner.ContainingNamespace, [Location.None], []);
                        rewriter._entries.Add(guard, label);
                    }
                    target = label;
                }
            }

            if (location.Block is { } block && (guards.IsDefaultOrEmpty || !ReferenceEquals(block, guards[^1])))
                rewriter.Add(block, Branch(state, equality, point.State, point.Label));

            prologue.Add(Branch(state, equality, point.State, target));
        }

        prologue.Add(new BoundGotoStatement(entry));
        return rewriter._branches.Count == 0 ? body : (BoundBlockStatement)rewriter.VisitBlockStatement(body)!;
    }

    private static BoundStatement Branch(FieldSymbol stateField, BoundBinaryOperator equality, int state, LabelSymbol target)
    {
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, state, stateField.Type);
        var condition = new BoundBinaryExpression(new BoundFieldAccess(stateField), equality, literal);
        return new BoundIfStatement(condition, new BoundBlockStatement([new BoundGotoStatement(target)]));
    }

    private void Add(BoundNode block, BoundStatement branch)
    {
        if (!_branches.TryGetValue(block, out var branches))
            _branches.Add(block, branches = []);
        branches.Add(branch);
    }

    public override BoundNode DefaultVisit(BoundNode boundNode) => boundNode;

    public override BoundNode VisitBlockStatement(BoundBlockStatement node)
    {
        var statements = RewriteStatements(node, node.Statements);
        return statements.IsDefault ? node : new BoundBlockStatement(statements, node.LocalsToDispose, node.IntroduceILScope);
    }

    public override BoundNode VisitBlockExpression(BoundBlockExpression node)
    {
        var statements = RewriteStatements(node, node.Statements);
        return statements.IsDefault ? node : new BoundBlockExpression(statements, node.UnitType, node.LocalsToDispose, node.IntroduceILScope);
    }

    private ImmutableArray<BoundStatement> RewriteStatements(BoundNode node, IEnumerable<BoundStatement> statements)
    {
        var items = statements.ToImmutableArray();
        ImmutableArray<BoundStatement>.Builder? changes = null;
        if (_branches.TryGetValue(node, out var branches))
        {
            changes = ImmutableArray.CreateBuilder<BoundStatement>(branches.Count + items.Length);
            changes.AddRange(branches);
        }

        for (var i = 0; i < items.Length; i++)
        {
            var original = items[i];
            var rewritten = VisitStatement(original) ?? original;
            if (changes is null && !ReferenceEquals(original, rewritten))
            {
                changes = ImmutableArray.CreateBuilder<BoundStatement>(items.Length);
                changes.AddRange(items, i);
            }
            changes?.Add(rewritten);
        }

        return changes is null ? default : changes.MoveToImmutable();
    }

    public override BoundNode VisitTryStatement(BoundTryStatement node)
    {
        var rewritten = (BoundTryStatement)base.VisitTryStatement(node)!;
        return _entries.TryGetValue(node.TryBlock, out var label) ? new BoundLabeledStatement(label, rewritten) : rewritten;
    }

    private readonly record struct ResumeLocation(BoundNode? Block, ImmutableArray<BoundBlockStatement> Guards);

    private sealed class Collector : BoundTreeWalker
    {
        internal readonly Dictionary<LabelSymbol, ResumeLocation> Locations = new(SymbolEqualityComparer.Default);
        private readonly List<BoundBlockStatement> _guards = [];
        private BoundNode? _block;

        internal Collector(ImmutableArray<AsyncResumePoint> points)
        {
            foreach (var point in points)
                Locations.Add(point.Label, default);
        }

        public override void VisitBlockStatement(BoundBlockStatement node) => VisitStatements(node, node.Statements);

        public override void VisitBlockExpression(BoundBlockExpression node) => VisitStatements(node, node.Statements);

        private void VisitStatements(BoundNode block, IEnumerable<BoundStatement> statements)
        {
            var previous = _block;
            _block = block;
            foreach (var statement in statements)
                VisitStatement(statement);
            _block = previous;
        }

        public override void VisitTryStatement(BoundTryStatement node)
        {
            _guards.Add(node.TryBlock);
            VisitBlockStatement(node.TryBlock);
            _guards.RemoveAt(_guards.Count - 1);
            foreach (var clause in node.CatchClauses)
                VisitCatchClause(clause);
            if (node.FinallyBlock is { } cleanup)
                VisitBlockStatement(cleanup);
        }

        public override void VisitLabeledStatement(BoundLabeledStatement node)
        {
            if (Locations.ContainsKey(node.Label))
                Locations[node.Label] = new ResumeLocation(_block, _guards.ToImmutableArray());
            base.VisitLabeledStatement(node);
        }
    }
}
