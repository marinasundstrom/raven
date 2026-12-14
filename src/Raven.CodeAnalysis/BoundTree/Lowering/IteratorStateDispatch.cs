using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct IteratorState(int Value, LabelSymbol Label);

internal sealed class IteratorStateDispatch(BinaryOperatorServices services, MethodSymbol owner, FieldSymbol state)
{
    private readonly List<LabelSymbol> _targets = [];
    private BoundBinaryOperator? _equality;
    private BoundBinaryOperator? _lessThan;

    internal int Count => _targets.Count;

    internal IteratorState Allocate()
    {
        var value = Count;
        var label = CreateLabel($"<>State_{value}");
        _targets.Add(label);
        return new IteratorState(value, label);
    }

    internal void AppendTo(List<BoundStatement> statements)
    {
        for (var i = 0; i < Count; i++)
            statements.Add(new BoundConditionalGotoStatement(_targets[i], IsState(i), jumpIfTrue: true));
    }

    internal BoundStatement Protect(BoundTryStatement region, int firstState)
    {
        if (firstState == Count)
            return region;

        // Only the dispatch inside a protected region may jump to its resume
        // labels. Each enclosing region sees the entry of the next inner one.
        var entry = CreateLabel("iterator_try_entry");
        var body = region.TryBlock;
        var original = body.Statements.ToImmutableArray();
        var statements = ImmutableArray.CreateBuilder<BoundStatement>(Count - firstState + original.Length);
        for (var i = firstState; i < Count; i++)
        {
            statements.Add(new BoundConditionalGotoStatement(_targets[i], IsState(i), jumpIfTrue: true));
            _targets[i] = entry;
        }

        statements.AddRange(original);
        var block = new BoundBlockStatement(statements.MoveToImmutable(), body.LocalsToDispose, body.IntroduceILScope);
        var rewritten = new BoundTryStatement(block, region.CatchClauses, region.FinallyBlock, region.Kind);
        var marker = new BoundLabeledStatement(entry, new BoundBlockStatement(ImmutableArray<BoundStatement>.Empty));
        return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(marker, rewritten));
    }

    internal BoundBinaryExpression IsState(int value)
    {
        var equality = _equality ??= Lookup(SyntaxKind.EqualsEqualsToken);
        return Compare(equality, value);
    }

    internal BoundBlockStatement GuardFinally(BoundBlockStatement block)
    {
        var lessThan = _lessThan ??= Lookup(SyntaxKind.LessThanToken);
        var guard = new BoundIfStatement(Compare(lessThan, 0), block);
        return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(guard));
    }

    private BoundBinaryExpression Compare(BoundBinaryOperator op, int value) =>
        new(new BoundFieldAccess(state), op, new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, state.Type));

    private BoundBinaryOperator Lookup(SyntaxKind kind)
    {
        var type = state.Type;
        if (BoundBinaryOperator.TryLookup(services, kind, type, type, out var op))
            return op;

        throw new InvalidOperationException($"Iterator lowering requires operator '{kind}'.");
    }

    private LabelSymbol CreateLabel(string name) =>
        new LabelSymbolImplementation(name, owner, owner.ContainingType, owner.ContainingNamespace, [Location.None], []);
}
