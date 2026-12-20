using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal class AsyncAwaitRewriter(
    SynthesizedAsyncStateMachineTypeSymbol machine,
    SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers builder,
    bool propagateCancellation,
    BinaryOperatorServices operators) : AsyncExpressionRewriter(machine)
{
    private readonly AsyncSuspensionLowering _suspensions = new(machine, builder, propagateCancellation);
    private readonly List<BoundBlockStatement> _guards = [];
    private readonly Dictionary<BoundBlockStatement, BoundBlockStatement> _blocks = new(ReferenceEqualityComparer.Instance);

    internal LabelSymbolImplementation? CancellationLabel => _suspensions.CancellationLabel;

    internal ImmutableArray<AsyncResumePoint> GetDispatches()
    {
        AsyncStateDispatch.RemapGuards(_suspensions.Points, _blocks);
        return _suspensions.Points.ToImmutableArray();
    }

    public override BoundNode VisitAwaitExpression(BoundAwaitExpression node)
    {
        var expression = VisitExpression(node.Expression) ?? node.Expression;
        var rewritten = node.Update(Substituter.Substitute(expression), Substituter.VisitType(node.ResultType),
            Substituter.VisitType(node.AwaiterType), Substituter.VisitMethod(node.GetAwaiterMethod),
            Substituter.VisitMethod(node.GetResultMethod), Substituter.VisitProperty(node.IsCompletedProperty));
        return _suspensions.Lower(rewritten, _guards.ToImmutableArray());
    }

    public override BoundNode VisitTryStatement(BoundTryStatement node)
    {
        _guards.Add(node.TryBlock);
        BoundBlockStatement body;
        try
        {
            body = (BoundBlockStatement)VisitBlockStatement(node.TryBlock)!;
        }
        finally
        {
            _guards.RemoveAt(_guards.Count - 1);
        }
        if (!ReferenceEquals(body, node.TryBlock))
            _blocks[node.TryBlock] = body;

        var clauses = node.CatchClauses;
        ImmutableArray<BoundCatchClause>.Builder? changes = null;
        var count = clauses.IsDefault ? 0 : clauses.Length;
        for (var i = 0; i < count; i++)
        {
            var clause = (BoundCatchClause)VisitCatchClause(clauses[i])!;
            if (!ReferenceEquals(clause, clauses[i]))
                (changes ??= clauses.ToBuilder())[i] = clause;
        }

        BoundBlockStatement? cleanup = null;
        if (node.FinallyBlock is { } original)
        {
            var rewritten = (BoundBlockStatement)VisitBlockStatement(original)!;
            // Suspending MoveNext is not an exit from the source scope.
            var state = new BoundFieldAccess(machine.StateField);
            if (!BoundBinaryOperator.TryLookup(operators, SyntaxKind.LessThanToken, state.Type, state.Type, out var less))
                throw new InvalidOperationException("Async lowering requires integer comparison.");

            var zero = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0, state.Type);
            cleanup = new BoundBlockStatement([new BoundIfStatement(new BoundBinaryExpression(state, less!, zero), rewritten)]);
        }

        return node.Update(body, changes?.MoveToImmutable() ?? clauses, cleanup, node.Kind);
    }

    public override BoundNode VisitTryExpression(BoundTryExpression node)
    {
        // Only actual suspension points count. An await may be hidden in a match arm.
        var count = _suspensions.Points.Count;
        var guard = new BoundBlockStatement([]);
        _guards.Add(guard);
        BoundExpression expression;
        try
        {
            expression = VisitExpression(node.Expression) ?? node.Expression;
        }
        finally
        {
            _guards.RemoveAt(_guards.Count - 1);
        }

        var type = node.Type ?? machine.Services.ErrorTypeSymbol;
        if (_suspensions.Points.Count == count)
            return node.Update(expression, node.ExceptionType, type, node.OkConstructor, node.ErrorConstructor);

        var resultType = Substituter.VisitType(type);
        var exceptionType = Substituter.VisitType(node.ExceptionType);
        var result = Local("$tryExprResult", resultType);
        var exception = Local("$tryExprException", exceptionType);
        var unit = machine.Services.GetSpecialType(SpecialType.System_Unit);

        // Keep resume labels in statement flow and the tail value inside its original scope.
        var block = expression as BoundBlockExpression;
        var statements = block?.Statements.ToList() ?? [];
        if (block is not null)
        {
            if (statements.Count > 0 && statements[^1] is BoundExpressionStatement tail)
            {
                expression = tail.Expression;
                statements.RemoveAt(statements.Count - 1);
            }
            else
            {
                expression = new BoundUnitExpression(unit);
            }
        }

        if (!SymbolEqualityComparer.Default.Equals(expression.Type, resultType))
            expression = Construct(Substituter.VisitMethod(node.OkConstructor), expression, statements);

        statements.Add(Assign(result, ConvertValue(expression, resultType), unit));
        var body = new BoundBlockStatement(statements, block?.LocalsToDispose ?? [], block?.IntroduceILScope ?? true);
        _blocks[guard] = body;

        var error = Construct(Substituter.VisitMethod(node.ErrorConstructor), new BoundLocalAccess(exception), null);
        var handler = new BoundBlockStatement([Assign(result, ConvertValue(error, resultType), unit)]);
        var clause = new BoundCatchClause(exceptionType, exception, null, null, handler);
        return new BoundBlockExpression([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(result, null)]),
            new BoundTryStatement(body, [clause], null, BoundTryStatementKind.ExceptionProjection),
            new BoundExpressionStatement(new BoundLocalAccess(result))
        ], unit);
    }

    private SourceLocalSymbol Local(string name, TypeSymbol type) =>
        new(name, type, true, machine.MoveNextMethod, machine, machine.ContainingNamespace, [Location.None], []);

    private static BoundExpressionStatement Assign(LocalSymbol local, BoundExpression value, TypeSymbol unit) =>
        new(new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), value, unit));

    private BoundObjectCreationExpression Construct(MethodSymbol constructor, BoundExpression value, List<BoundStatement>? effects)
    {
        var parameters = constructor.Parameters;
        if (parameters.Length == 0)
        {
            effects?.Add(new BoundExpressionStatement(value));
            return new BoundObjectCreationExpression(constructor, []);
        }
        return new BoundObjectCreationExpression(constructor, [ConvertValue(value, parameters[0].Type)]);
    }

    private BoundExpression ConvertValue(BoundExpression expression, TypeSymbol target)
    {
        var source = expression.Type ?? machine.Services.ErrorTypeSymbol;
        if (SymbolEqualityComparer.Default.Equals(source, target))
            return expression;

        var conversion = operators.ClassifyConversion(source, target, includeUserDefined: true);
        return conversion.Exists && !conversion.IsIdentity ? new BoundConversionExpression(expression, target, conversion) : expression;
    }
}
