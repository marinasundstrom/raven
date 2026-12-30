using System.Collections.Immutable;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal static class LinearBodyStatements
{
    internal static BoundStatement Normalize(BoundStatement statement)
    {
        if (statement is not BoundExpressionStatement discarded)
            return statement;

        // A return already carries the method return conversion. Conversions
        // around it cannot run, but keep conversions around ordinary values.
        var expression = Unwrap(discarded.Expression);
        var terminal = expression;
        while (terminal is BoundConversionExpression { IsUserDefined: false } conversion)
            terminal = Unwrap(conversion.Expression);

        return terminal switch
        {
            BoundReturnExpression returned => new BoundReturnStatement(returned.Expression),
            BoundBlockExpression block when BoundNodeFacts.IsAbruptExpression(block) =>
                new BoundBlockStatement(block.Statements, block.LocalsToDispose),
            _ when ReferenceEquals(expression, discarded.Expression) => statement,
            _ => new BoundExpressionStatement(expression)
        };
    }

    private static BoundExpression Unwrap(BoundExpression expression)
    {
        while (true)
        {
            switch (expression)
            {
                case BoundRequiredResultExpression required:
                    expression = required.Operand;
                    break;
                case BoundParenthesizedExpression grouped:
                    expression = grouped.Expression;
                    break;
                default:
                    return expression;
            }
        }
    }

    internal static IEnumerable<BoundStatement> Flatten(BoundStatement input)
    {
        var statement = Normalize(input);
        if (statement is BoundBlockStatement { LocalsToDispose.IsEmpty: true } block)
        {
            foreach (var child in block.Statements)
                foreach (var nested in Flatten(child))
                    yield return nested;
        }
        else if (statement is BoundLocalDeclarationStatement { IsUsing: false } declaration &&
            declaration.Declarators.Any(static variable => variable.Initializer is BoundBlockExpression))
        {
            foreach (var variable in declaration.Declarators)
            {
                if (variable.FixedAddressInitializer is null && variable.FixedPinnedLocal is null &&
                    variable.Initializer is BoundBlockExpression { LocalsToDispose.IsEmpty: true } initializer)
                {
                    var parts = initializer.Statements.ToImmutableArray();
                    if (!parts.IsEmpty && parts[^1] is BoundExpressionStatement trailing)
                    {
                        // Hoist the prefix at the declaration boundary so early returns
                        // do not execute inside a value expression.
                        for (var i = 0; i < parts.Length - 1; i++)
                            foreach (var nested in Flatten(parts[i]))
                                yield return nested;
                        yield return new BoundLocalDeclarationStatement([
                            new BoundVariableDeclarator(variable.Local, trailing.Expression)]);
                        continue;
                    }
                }
                yield return new BoundLocalDeclarationStatement([variable]);
            }
        }
        else
        {
            yield return statement;
            if (statement is BoundLabeledStatement labeled)
                foreach (var nested in Flatten(labeled.Statement))
                    yield return nested;
        }
    }

    // Only the prefix runs before the trailing value. Collect labels before
    // resolving jumps so forward and backward branches follow the same rule.
    internal static BoundStatement? FirstExit(ImmutableArray<BoundStatement> statements)
    {
        if (statements.Length <= 1)
            return null;
        var scan = new ExitScan();
        for (var i = 0; i < statements.Length - 1; i++)
            scan.Visit(statements[i]);
        return scan.FirstExit();
    }

    private sealed class ExitScan
    {
        private HashSet<LabelSymbol>? _labels;
        private List<BoundStatement>? _transfers;

        internal void Visit(BoundStatement input)
        {
            var statement = Normalize(input);
            switch (statement)
            {
                case BoundReturnStatement or BoundGotoStatement or BoundConditionalGotoStatement:
                    (_transfers ??= []).Add(statement);
                    break;
                case BoundLabeledStatement labeled:
                    (_labels ??= new(SymbolEqualityComparer.Default)).Add(labeled.Label);
                    Visit(labeled.Statement);
                    break;
                case BoundIfStatement conditional:
                    Visit(conditional.ThenNode);
                    if (conditional.ElseNode is { } alternative)
                        Visit(alternative);
                    break;
                case BoundBlockStatement block:
                    VisitAll(block.Statements);
                    break;
                case BoundExpressionStatement { Expression: BoundBlockExpression value }:
                    VisitAll(value.Statements);
                    break;
                case BoundLocalDeclarationStatement declaration:
                    foreach (var variable in declaration.Declarators)
                        if (variable.Initializer is BoundBlockExpression initializer)
                            VisitAll(initializer.Statements);
                    break;
            }
        }

        private void VisitAll(IEnumerable<BoundStatement> statements)
        {
            foreach (var statement in statements)
                Visit(statement);
        }

        internal BoundStatement? FirstExit()
        {
            if (_transfers is null)
                return null;
            foreach (var statement in _transfers)
            {
                switch (statement)
                {
                    case BoundGotoStatement jump when _labels?.Contains(jump.Target) == true:
                    case BoundConditionalGotoStatement branch when _labels?.Contains(branch.Target) == true:
                        continue;
                    default:
                        return statement;
                }
            }
            return null;
        }
    }
}
