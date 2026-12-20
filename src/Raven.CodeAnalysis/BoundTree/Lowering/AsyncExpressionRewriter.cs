using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal class AsyncExpressionRewriter(SynthesizedAsyncStateMachineTypeSymbol machine) : AsyncStorageRewriter(machine)
{
    protected AsyncMethodExpressionSubstituter Substituter { get; } = new(machine);

    // Suspension points must be registered before dispatch is built. A lazy
    // visitor would also lower the same await again on a second enumeration.
    public override IEnumerable<T> VisitList<T>(IEnumerable<T> nodes)
    {
        if (nodes is not IReadOnlyList<T> items)
        {
            var owned = nodes.ToArray();
            for (var i = 0; i < owned.Length; i++)
                owned[i] = (T)(Visit(owned[i]) ?? owned[i]);
            return owned;
        }

        T[]? changes = null;
        for (var i = 0; i < items.Count; i++)
        {
            var item = items[i];
            var result = Visit(item) ?? item;
            if (!ReferenceEquals(item, result))
                (changes ??= items.ToArray())[i] = (T)result;
        }
        return changes ?? nodes;
    }

    // Nested callables have their own builder, storage and suspension points.
    public override BoundNode VisitFunctionExpression(BoundFunctionExpression node) => node;

    public override BoundNode VisitFunctionStatement(BoundFunctionStatement node) => node;

    public override BoundNode VisitBinaryExpression(BoundBinaryExpression node) =>
        Substituter.Substitute((BoundBinaryExpression)base.VisitBinaryExpression(node)!);

    public override BoundNode VisitUnaryExpression(BoundUnaryExpression node) =>
        Substituter.Substitute((BoundUnaryExpression)base.VisitUnaryExpression(node)!);

    public override BoundNode VisitInvocationExpression(BoundInvocationExpression node) =>
        Substituter.Substitute(AsyncMethodExpressionSubstituter.RewriteInvocation(this, node));

    public override BoundNode VisitObjectCreationExpression(BoundObjectCreationExpression node)
    {
        var receiver = VisitExpression(node.Receiver) ?? node.Receiver;
        var arguments = VisitList(node.Arguments);
        var initializer = node.Initializer is { } original
            ? original.Update(VisitList(original.Entries))
            : null;
        return node.Update(node.Constructor, arguments, receiver, initializer);
    }

    public override BoundNode VisitDictionaryExpression(BoundDictionaryExpression node) =>
        new DictionaryLowering(this).Lower(node, visitSymbols: false);

    public override BoundNode VisitBlockExpression(BoundBlockExpression node) =>
        node.Update(VisitList(node.Statements), node.UnitType, node.LocalsToDispose, node.IntroduceILScope);

    public override BoundNode DefaultVisit(BoundNode node) => node;
}
