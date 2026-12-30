using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal sealed class OutParameterAssignmentAnalyzer(OutParameterFlow flow,
    ImmutableArray<ParameterSymbol> outParameters, DiagnosticBag diagnostics, Location returnLocation)
{
    private readonly Stack<AnalysisState> _breakExits = new();

    internal static void Analyze(OutParameterFlow flow, ImmutableArray<ParameterSymbol> outParameters,
        BoundBlockStatement body, DiagnosticBag diagnostics, Location returnLocation, Location exitLocation)
    {
        var analyzer = new OutParameterAssignmentAnalyzer(flow, outParameters, diagnostics, returnLocation);
        var state = analyzer.AnalyzeStatements(body.Statements,
            ImmutableHashSet<ParameterSymbol>.Empty.WithComparer(SymbolEqualityComparer.Default));
        if (state.CompletesNormally)
            analyzer.ReportMissing(state.Assigned, exitLocation);
    }

    private AnalysisState AnalyzeStatement(BoundStatement statement, ImmutableHashSet<ParameterSymbol> assigned)
    {
        switch (statement)
        {
            case BoundBlockStatement block:
                return AnalyzeStatements(block.Statements, assigned);
            case BoundExpressionStatement expressionStatement:
                return AnalyzeExpression(expressionStatement.Expression, assigned);
            case BoundAssignmentStatement assignmentStatement:
                return new AnalysisState(MarkAssignedExpression(assignmentStatement.Expression, assigned), true);
            case BoundLocalDeclarationStatement declaration:
                var declarationState = new AnalysisState(assigned, true);
                foreach (var declarator in declaration.Declarators)
                {
                    if (!declarationState.CompletesNormally)
                        break;
                    if (declarator.Initializer is { } initializer)
                        declarationState = AnalyzeExpression(initializer, declarationState.Assigned);
                }
                return declarationState;
            case BoundReturnStatement returnStatement:
                return AnalyzeReturn(returnStatement.Expression, assigned);
            case BoundThrowStatement:
                return new AnalysisState(assigned, false);
            case BoundBreakStatement:
                return RecordBreak(assigned);
            case BoundContinueStatement:
                return new AnalysisState(assigned, false);
            case BoundIfStatement ifStatement:
                return AnalyzeIf(ifStatement, assigned);
            case BoundWhileStatement whileStatement:
                var condition = AnalyzeCondition(whileStatement.Condition, assigned);
                var whileExit = condition.WhenFalse;
                if (condition.WhenTrue.CompletesNormally)
                {
                    var breaks = AnalyzeLoopBody(whileStatement.Body, condition.WhenTrue.Assigned);
                    whileExit = Merge(whileExit, breaks);
                }
                return new AnalysisState(whileExit.Assigned, whileExit.CompletesNormally && flow.CanCompleteNormally(whileStatement));
            case BoundLoopStatement loopStatement:
                return AnalyzeLoopBody(loopStatement.Body, assigned);
            case BoundForStatement forStatement:
                // The collection is evaluated even if the body never runs.
                var collection = AnalyzeExpression(forStatement.Collection, assigned);
                if (collection.CompletesNormally)
                    AnalyzeLoopBody(forStatement.Body, collection.Assigned);
                return collection;
            case BoundMatchStatement matchStatement:
                return AnalyzeMatch(matchStatement.Expression, matchStatement.Arms, assigned, flow.IsExhaustive(matchStatement));
            case BoundLockStatement lockStatement:
                return AnalyzeStatement(
                    lockStatement.Body,
                    MarkAssignedExpression(lockStatement.Expression, assigned));
            case BoundTryStatement tryStatement:
                return AnalyzeTry(tryStatement, assigned);
            default:
                return new AnalysisState(assigned, true);
        }
    }

    private AnalysisState AnalyzeLoopBody(
        BoundStatement body,
        ImmutableHashSet<ParameterSymbol> assigned)
    {
        _breakExits.Push(new AnalysisState(assigned, false));
        AnalyzeStatement(body, assigned);
        return _breakExits.Pop();
    }

    private AnalysisState RecordBreak(ImmutableHashSet<ParameterSymbol> assigned)
    {
        if (_breakExits.Count > 0)
            _breakExits.Push(Merge(_breakExits.Pop(), new AnalysisState(assigned, true)));

        return new AnalysisState(assigned, false);
    }

    private AnalysisState AnalyzeIf(BoundIfStatement ifStatement, ImmutableHashSet<ParameterSymbol> assigned)
    {
        var (whenTrue, whenFalse) = AnalyzeCondition(ifStatement.Condition, assigned);
        var thenState = whenTrue.CompletesNormally
            ? AnalyzeStatement(ifStatement.ThenNode, whenTrue.Assigned)
            : whenTrue;
        var elseState = whenFalse.CompletesNormally && ifStatement.ElseNode is { } alternative
            ? AnalyzeStatement(alternative, whenFalse.Assigned)
            : whenFalse;
        return Merge(thenState, elseState);
    }

    private (AnalysisState WhenTrue, AnalysisState WhenFalse) AnalyzeCondition(
        BoundExpression expression, ImmutableHashSet<ParameterSymbol> assigned)
    {
        switch (expression)
        {
            case BoundLiteralExpression { Value: bool value }:
                return (new AnalysisState(assigned, value), new AnalysisState(assigned, !value));
            case BoundParenthesizedExpression parenthesized:
                return AnalyzeCondition(parenthesized.Expression, assigned);
            case BoundConversionExpression { IsIdentity: true } conversion:
                return AnalyzeCondition(conversion.Expression, assigned);
            case BoundUnaryExpression { Operator.OperatorKind: BoundUnaryOperatorKind.LogicalNot } negation:
                var operand = AnalyzeCondition(negation.Operand, assigned);
                return (operand.WhenFalse, operand.WhenTrue);
            case BoundBinaryExpression { Operator.OperatorKind: BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr } binary:
                var left = AnalyzeCondition(binary.Left, assigned);
                var isAnd = binary.Operator.OperatorKind == BinaryOperatorKind.LogicalAnd;
                var evaluateRight = isAnd ? left.WhenTrue : left.WhenFalse;
                if (!evaluateRight.CompletesNormally)
                    return left;
                var right = AnalyzeCondition(binary.Right, evaluateRight.Assigned);
                // Only paths that actually evaluated the right operand inherit its assignments.
                return isAnd
                    ? (right.WhenTrue, Merge(left.WhenFalse, right.WhenFalse))
                    : (Merge(left.WhenTrue, right.WhenTrue), right.WhenFalse);
            default:
                var state = AnalyzeExpression(expression, assigned);
                return (state, state);
        }
    }

    private static AnalysisState Merge(AnalysisState left, AnalysisState right)
    {
        if (!left.CompletesNormally)
            return right;
        if (!right.CompletesNormally)
            return left;
        return new AnalysisState(left.Assigned.Intersect(right.Assigned), true);
    }

    private AnalysisState AnalyzeTry(BoundTryStatement tryStatement, ImmutableHashSet<ParameterSymbol> assigned)
    {
        var result = AnalyzeStatements(tryStatement.TryBlock.Statements, assigned);
        foreach (var clause in tryStatement.CatchClauses)
            result = Merge(result, AnalyzeStatements(clause.Block.Statements, assigned));

        if (tryStatement.FinallyBlock is not { } cleanup)
            return result;

        var final = AnalyzeStatements(cleanup.Statements, result.CompletesNormally ? result.Assigned : assigned);
        return new AnalysisState(final.Assigned, result.CompletesNormally && final.CompletesNormally);
    }

    private AnalysisState AnalyzeMatch(BoundExpression expression, ImmutableArray<BoundMatchArm> arms,
        ImmutableHashSet<ParameterSymbol> assigned, bool exhaustive)
    {
        var input = AnalyzeExpression(expression, assigned);
        if (!input.CompletesNormally)
            return input;

        // Only a non-exhaustive statement can fall through without selecting an arm.
        var result = new AnalysisState(input.Assigned, !exhaustive);
        foreach (var arm in arms)
        {
            var entry = arm.Guard is { } guard ? AnalyzeCondition(guard, input.Assigned).WhenTrue : input;
            if (entry.CompletesNormally)
                result = Merge(result, AnalyzeExpression(arm.Expression, entry.Assigned));
        }
        return result;
    }

    private AnalysisState AnalyzeExpression(
        BoundExpression expression,
        ImmutableHashSet<ParameterSymbol> assigned)
    {
        switch (expression)
        {
            case BoundParenthesizedExpression parenthesized:
                return AnalyzeExpression(parenthesized.Expression, assigned);
            case BoundConversionExpression conversion:
                return AnalyzeExpression(conversion.Expression, assigned);
            case BoundIfExpression conditional:
                var condition = AnalyzeCondition(conditional.Condition, assigned);
                var whenTrue = condition.WhenTrue.CompletesNormally
                    ? AnalyzeExpression(conditional.ThenBranch, condition.WhenTrue.Assigned)
                    : condition.WhenTrue;
                var whenFalse = condition.WhenFalse.CompletesNormally && conditional.ElseBranch is { } alternative
                    ? AnalyzeExpression(alternative, condition.WhenFalse.Assigned)
                    : condition.WhenFalse;
                return Merge(whenTrue, whenFalse);
            case BoundMatchExpression match:
                return AnalyzeMatch(match.Expression, match.Arms, assigned, exhaustive: true);
            case BoundBinaryExpression { Operator.OperatorKind: BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr } binary:
                var paths = AnalyzeCondition(binary, assigned);
                return Merge(paths.WhenTrue, paths.WhenFalse);
            case BoundBlockExpression block:
                return AnalyzeStatements(block.Statements, assigned);
            case BoundReturnExpression returnExpression:
                return AnalyzeReturn(returnExpression.Expression, assigned);
            case BoundInvocationExpression invocation when BoundNodeFacts.IsTerminalRuntimeFault(invocation.Method):
            case BoundThrowExpression:
                return new AnalysisState(assigned, false);
            case BoundBreakExpression:
                return RecordBreak(assigned);
            case BoundContinueExpression:
                return new AnalysisState(assigned, false);
            case BoundYieldExpression yieldExpression:
                return new AnalysisState(MarkAssignedExpression(yieldExpression.Expression, assigned), true);
            case BoundRequiredResultExpression required:
                return AnalyzeExpression(required.Operand, assigned);
            default:
                return new AnalysisState(MarkAssignedExpression(expression, assigned), true);
        }
    }

    private AnalysisState AnalyzeReturn(
        BoundExpression? expression,
        ImmutableHashSet<ParameterSymbol> assigned)
    {
        // Evaluate the return value before checking normal method exit. A direct
        // call can assign forwarded out storage while producing that value.
        var state = expression is null
            ? new AnalysisState(assigned, true)
            : AnalyzeExpression(expression, assigned);
        if (state.CompletesNormally)
            ReportMissing(state.Assigned, returnLocation);
        return new AnalysisState(state.Assigned, false);
    }

    private AnalysisState AnalyzeStatements(
        IEnumerable<BoundStatement> statements,
        ImmutableHashSet<ParameterSymbol> assigned)
    {
        var current = new AnalysisState(assigned, true);
        foreach (var statement in statements)
        {
            if (!current.CompletesNormally)
                break;

            current = AnalyzeStatement(statement, current.Assigned);
        }

        return current;
    }

    private ImmutableHashSet<ParameterSymbol> MarkAssignedExpression(BoundExpression? expression, ImmutableHashSet<ParameterSymbol> assigned)
    {
        if (expression is null)
            return assigned;

        if (expression is BoundParenthesizedExpression parenthesized)
            return MarkAssignedExpression(parenthesized.Expression, assigned);

        if (expression is BoundConversionExpression conversion)
            return MarkAssignedExpression(conversion.Expression, assigned);

        if (expression is BoundUnaryExpression unary)
            return MarkAssignedExpression(unary.Operand, assigned);

        if (expression is BoundBinaryExpression binary)
        {
            var afterLeft = MarkAssignedExpression(binary.Left, assigned);
            return binary.Operator.OperatorKind is BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr
                ? afterLeft
                : MarkAssignedExpression(binary.Right, afterLeft);
        }

        if (expression is BoundByRefAssignmentExpression { Reference: BoundParameterAccess parameterAccess } byRef)
            return MarkAssignedParameter(parameterAccess.Parameter, MarkAssignedExpression(byRef.Right, assigned));

        if (expression is BoundParameterAssignmentExpression parameterAssignment)
            return MarkAssignedParameter(parameterAssignment.Parameter, MarkAssignedExpression(parameterAssignment.Right, assigned));

        if (expression is BoundAssignmentExpression assignment)
            return MarkAssignedExpression(assignment.Right, MarkAssignedExpression(assignment.Left, assigned));

        // A direct call evaluates to completion before the following statement.
        // An out argument assigns the forwarded storage on every normal return;
        // ref/in arguments provide no such guarantee. Do not infer this for calls
        // nested inside conditional expressions or deferred function bodies.
        if (expression is BoundInvocationExpression invocation)
        {
            var parameters = invocation.Method.Parameters;
            var index = invocation.ExtensionReceiver is null ? 0 : 1;
            foreach (var argument in invocation.Arguments)
            {
                if (index >= parameters.Length)
                    break;
                if (parameters[index++].RefKind != RefKind.Out)
                    continue;
                var forwarded = argument switch
                {
                    BoundAddressOfExpression { Symbol: ParameterSymbol symbol } => symbol,
                    BoundParameterAccess access => access.Parameter,
                    _ => null
                };
                if (forwarded is not null)
                    assigned = MarkAssignedParameter(forwarded, assigned);
            }
        }

        var collector = new AssignedOutParameterCollector(this, assigned);
        collector.VisitExpression(expression);
        return collector.Assigned;
    }

    private ImmutableHashSet<ParameterSymbol> MarkAssignedParameter(ParameterSymbol parameter, ImmutableHashSet<ParameterSymbol> assigned)
    {
        foreach (var outParameter in outParameters)
        {
            if (SymbolEqualityComparer.Default.Equals(outParameter, parameter))
                return assigned.Add(outParameter);
        }

        return assigned;
    }

    private void ReportMissing(ImmutableHashSet<ParameterSymbol> assigned, Location location)
    {
        foreach (var parameter in outParameters)
        {
            if (!assigned.Contains(parameter))
                diagnostics.ReportUnassignedOutParameter(parameter.Name, location);
        }
    }

    private readonly record struct AnalysisState(ImmutableHashSet<ParameterSymbol> Assigned, bool CompletesNormally);

    private sealed class AssignedOutParameterCollector(OutParameterAssignmentAnalyzer analyzer,
        ImmutableHashSet<ParameterSymbol> assigned) : BoundTreeWalker
    {
        public ImmutableHashSet<ParameterSymbol> Assigned { get; private set; } = assigned;

        public override void VisitParameterAssignmentExpression(BoundParameterAssignmentExpression node)
        {
            base.VisitParameterAssignmentExpression(node);
            Assigned = analyzer.MarkAssignedParameter(node.Parameter, Assigned);
        }

        public override void VisitByRefAssignmentExpression(BoundByRefAssignmentExpression node)
        {
            base.VisitByRefAssignmentExpression(node);
            if (node.Reference is BoundParameterAccess access)
                Assigned = analyzer.MarkAssignedParameter(access.Parameter, Assigned);
        }

        public override void VisitFunctionExpression(BoundFunctionExpression node)
        {
        }
    }
}
