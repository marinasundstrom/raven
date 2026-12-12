using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Raven.CodeAnalysis;

internal readonly struct PropagationStatements(BoundTreeRewriter visitor, PropagationInitializerServices services)
{
    internal void AppendDeclaration(BoundLocalDeclarationStatement node, List<BoundStatement> statements)
    {
        var items = node.Declarators.ToImmutableArray();
        var initializers = new PropagationInitializers(visitor, services);
        ImmutableArray<BoundVariableDeclarator>.Builder? pending = null;
        for (var i = 0; i < items.Length; i++)
        {
            var item = items[i];
            var lowering = initializers.Rewrite(item.Initializer);
            var rewritten = lowering is null
                ? visitor.VisitVariableDeclarator(item) as BoundVariableDeclarator ?? item
                : item.Update(item.Local, lowering.SuccessExpression, item.FixedAddressInitializer, item.FixedPinnedLocal);

            if (pending is null)
            {
                if (lowering is null && ReferenceEquals(rewritten, item))
                    continue;

                pending = ImmutableArray.CreateBuilder<BoundVariableDeclarator>(items.Length);
                for (var j = 0; j < i; j++)
                    pending.Add(items[j]);
            }

            if (lowering is not null)
            {
                if (pending.Count != 0)
                {
                    statements.Add(new BoundLocalDeclarationStatement(pending.ToImmutable(), node.IsUsing));
                    pending.Clear();
                }
                statements.AddRange(lowering.Statements);
                // Open the cleanup scope before evaluating the next initializer.
                statements.Add(new BoundLocalDeclarationStatement(ImmutableArray.Create(rewritten), node.IsUsing));
                continue;
            }
            pending.Add(rewritten);
        }

        if (pending is null)
            statements.Add(node);
        else if (pending.Count != 0)
            statements.Add(new BoundLocalDeclarationStatement(pending.ToImmutable(), node.IsUsing));
    }

    internal void AppendExpression(BoundExpressionStatement node, List<BoundStatement> statements, bool usesContract)
    {
        var expression = Unwrap(node.Expression);
        var lowering = new PropagationInitializers(visitor, services).Rewrite(expression);
        if (lowering is null)
        {
            var value = expression is BoundPropagateExpression ? node.Expression : visitor.VisitExpression(node.Expression) ?? node.Expression;
            statements.Add(node.Update(value));
            return;
        }

        statements.AddRange(lowering.Statements);
        // A contract's logical Void output has no runtime value to load.
        if (usesContract && expression is BoundPropagateExpression &&
            lowering.SuccessExpression.Type?.SpecialType == SpecialType.System_Void)
            return;

        statements.Add(new BoundExpressionStatement(lowering.SuccessExpression));
    }

    internal bool TryAppendDiscard(BoundStatement statement, List<BoundStatement> statements)
    {
        var expression = statement switch
        {
            BoundExpressionStatement item => item.Expression,
            BoundAssignmentStatement assignment => assignment.Expression,
            _ => null
        };
        if (expression is not BoundPatternAssignmentExpression { Pattern: BoundDiscardPattern } discard ||
            Unwrap(discard.Right) is not BoundPropagateExpression node ||
            services.RewritePropagation(node) is not { } lowering)
            return false;

        statements.AddRange(lowering.Statements);
        return true;
    }

    private static BoundExpression Unwrap(BoundExpression value)
    {
        while (value is BoundParenthesizedExpression group)
            value = group.Expression;
        return value;
    }
}
