using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal readonly record struct AsyncProtectedExits(
    bool HasReturn,
    TypeSymbol? ReturnType,
    ImmutableArray<LabelSymbol> ExternalGotoTargets)
{
    internal static AsyncProtectedExits Collect(BoundNode node)
    {
        var collector = new Collector();
        collector.Visit(node);
        return collector.Finish();
    }

    private sealed class Collector : BoundTreeWalker
    {
        private readonly HashSet<LabelSymbol> _labels = new(SymbolEqualityComparer.Default);
        private readonly ImmutableArray<LabelSymbol>.Builder _targets = ImmutableArray.CreateBuilder<LabelSymbol>(0);
        private bool _hasReturn;
        private TypeSymbol? _returnType;

        internal AsyncProtectedExits Finish()
        {
            // Resolve forward jumps after seeing every label. Adding external targets
            // to the same set keeps only their first occurrence, in encounter order.
            var count = 0;
            for (var i = 0; i < _targets.Count; i++)
            {
                var target = _targets[i];
                if (_labels.Add(target))
                    _targets[count++] = target;
            }

            _targets.Count = count;
            return new AsyncProtectedExits(_hasReturn, _returnType, _targets.DrainToImmutable());
        }

        public override void VisitLabeledStatement(BoundLabeledStatement node)
        {
            _labels.Add(node.Label);
            base.VisitLabeledStatement(node);
        }

        public override void VisitReturnStatement(BoundReturnStatement node)
        {
            _hasReturn = true;
            _returnType ??= node.Expression?.Type;
            base.VisitReturnStatement(node);
        }

        public override void VisitGotoStatement(BoundGotoStatement node) => _targets.Add(node.Target);

        public override void VisitConditionalGotoStatement(BoundConditionalGotoStatement node)
        {
            base.VisitConditionalGotoStatement(node);
            _targets.Add(node.Target);
        }

        public override void VisitFunctionExpression(BoundFunctionExpression node) { }

        public override void VisitFunctionStatement(BoundFunctionStatement node) { }
    }
}
