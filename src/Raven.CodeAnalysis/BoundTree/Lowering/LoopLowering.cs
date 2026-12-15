using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal interface LoopLoweringServices
{
    LabelSymbol CreateLoopLabel(string prefix);
    bool CanExpand(BoundForStatement node);
    BoundStatement ExpandFor(BoundForStatement node, LabelSymbol end, LabelSymbol next);
    BoundStatement VisitRetainedFor(BoundForStatement node);
}

internal readonly record struct LoopTargets(LabelSymbol? End, LabelSymbol? Next);

internal sealed class LoopLowering(BoundTreeRewriter visitor, LoopLoweringServices services)
{
    private LoopTargets _current;
    private readonly Dictionary<LabelSymbol, LoopTargets> _named = new(SymbolEqualityComparer.Default);

    internal BoundStatement VisitBody(BoundStatement body, LabelSymbol end, LabelSymbol next)
    {
        var outer = _current;
        _current = new LoopTargets(end, next);
        try
        {
            return visitor.VisitStatement(body);
        }
        finally
        {
            _current = outer;
        }
    }

    internal BoundStatement RewriteFor(BoundForStatement node)
    {
        if (services.CanExpand(node))
            return ExpandFor(node);

        // A retained for owns unlabelled transfers but can still target an outer label.
        var outer = _current;
        _current = default;
        try
        {
            return services.VisitRetainedFor(node);
        }
        finally
        {
            _current = outer;
        }
    }

    private static string Prefix(BoundForStatement node) => node.Iteration.Kind switch
    {
        ForIterationKind.Generic => "iterator",
        ForIterationKind.Range => "range",
        _ => "for"
    };

    internal BoundStatement ExpandFor(BoundForStatement node)
    {
        var prefix = Prefix(node);
        return services.ExpandFor(node,
            services.CreateLoopLabel(node.Iteration.Kind == ForIterationKind.Generic ? "iterator_end" : prefix + "_break"),
            services.CreateLoopLabel(prefix + "_continue"));
    }

    internal BoundStatement RewriteWhile(BoundWhileStatement node)
        => RewriteLoop(node.Body, node.Condition, services.CreateLoopLabel("while_break"), services.CreateLoopLabel("while_continue"));

    internal BoundStatement RewriteLoop(BoundLoopStatement node)
        => RewriteLoop(node.Body, null, services.CreateLoopLabel("loop_break"), services.CreateLoopLabel("loop_continue"));

    private BoundStatement RewriteLoop(BoundStatement body, BoundExpression? condition, LabelSymbol end, LabelSymbol next)
    {
        var header = condition is null
            ? new BoundBlockStatement([])
            : new BoundBlockStatement([new BoundConditionalGotoStatement(end, visitor.VisitExpression(condition)!, false)]);
        return new BoundBlockStatement([
            new BoundLabeledStatement(next, header),
            VisitBody(body, end, next),
            new BoundGotoStatement(next, isBackward: true),
            new BoundLabeledStatement(end, new BoundBlockStatement([]))
        ]);
    }

    internal BoundStatement? RewriteLabeled(BoundLabeledStatement node, bool forOnly)
    {
        BoundStatement current = node;
        while (current is BoundLabeledStatement labeled)
            current = labeled.Statement;

        var prefix = current switch
        {
            BoundForStatement iterator when services.CanExpand(iterator) => Prefix(iterator),
            BoundWhileStatement when !forOnly => "while",
            BoundLoopStatement when !forOnly => "loop",
            _ => null
        };
        if (prefix is null)
            return null;

        var end = services.CreateLoopLabel(prefix + "_break");
        var next = services.CreateLoopLabel(prefix + "_continue");
        var targets = new LoopTargets(end, next);
        var labels = new List<LabelSymbol>();
        for (BoundStatement cursor = node; cursor is BoundLabeledStatement label; cursor = label.Statement)
        {
            labels.Add(label.Label);
            _named[label.Label] = targets;
        }

        try
        {
            BoundStatement result = current switch
            {
                BoundForStatement iterator => services.ExpandFor(iterator, end, next),
                BoundWhileStatement test => RewriteLoop(test.Body, test.Condition, end, next),
                _ => RewriteLoop(((BoundLoopStatement)current).Body, null, end, next)
            };
            for (var i = labels.Count - 1; i >= 0; i--)
                result = new BoundLabeledStatement(labels[i], result);
            return result;
        }
        finally
        {
            foreach (var label in labels)
                _named.Remove(label);
        }
    }

    internal BoundGotoStatement? Transfer(LabelSymbol? label, bool isContinue)
    {
        var targets = _current;
        if (label is not null && !_named.TryGetValue(label, out targets))
            return null;
        var target = isContinue ? targets.Next : targets.End;
        return target is null ? null : new BoundGotoStatement(target, isBackward: isContinue);
    }

    internal BoundBlockExpression TransferExpression(LabelSymbol? label, bool isContinue, TypeSymbol type)
    {
        // Retained loops resolve their own labels when emitting statement branches.
        BoundStatement branch = Transfer(label, isContinue) is { } transfer
            ? transfer : isContinue ? new BoundContinueStatement(label) : new BoundBreakStatement(label);
        return new BoundBlockExpression([branch], type);
    }
}
