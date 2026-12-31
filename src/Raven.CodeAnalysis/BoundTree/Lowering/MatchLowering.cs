using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface MatchLoweringServices
{
    TypeSymbol NullType { get; }
    TypeSymbol ErrorType { get; }
    TypeSymbol BooleanType { get; }
    TypeSymbol UnitType { get; }
    LocalSymbol CreateLocal(string name, TypeSymbol type, bool isMutable);
    LabelSymbol CreateEndLabel();
    BoundExpression ConvertResult(BoundExpression expression, TypeSymbol type);
    BoundStatement CreateFallback();
}

internal readonly struct MatchLowering(BoundTreeRewriter visitor, MatchLoweringServices services)
{
    internal BoundBlockStatement RewriteStatement(BoundMatchStatement node)
        => new(Rewrite(node.Expression, node.Arms, null));

    internal BoundBlockExpression RewriteExpression(BoundMatchExpression node)
        => new(Rewrite(node.Expression, node.Arms, node.Type ?? services.ErrorType), services.UnitType);

    private List<BoundStatement> Rewrite(BoundExpression input, ImmutableArray<BoundMatchArm> arms, TypeSymbol? resultType)
    {
        var statements = new List<BoundStatement>(arms.Length + (resultType is null ? 3 : 5));
        var expression = visitor.VisitExpression(input) ?? input;
        // A failed guard can assign the source local before the next arm runs.
        var source = expression is BoundLocalAccess { Local.IsMutable: false } access
            ? access.Local
            : Declare(statements, "match_scrutinee", expression.Type ?? services.ErrorType, expression);
        var result = resultType is null ? null : Declare(statements, "match_result", resultType, null);
        var patterns = new PatternLowering(visitor, services.NullType);
        var booleanType = services.BooleanType;
        LabelSymbol? end = null;
        var needsFallback = true;
        for (var i = 0; i < arms.Length; i++)
        {
            var arm = arms[i];
            var pattern = patterns.Rewrite(arm.Pattern, expression.Type);
            var guard = arm.Guard is { } test ? visitor.VisitExpression(test) : null;
            var value = visitor.VisitExpression(arm.Expression) ?? arm.Expression;
            var body = result is null ? AsStatement(value) : AssignResult(result, value);

            if (i == arms.Length - 1 && guard is null && pattern is BoundDiscardPattern)
            {
                statements.Add(body);
                needsFallback = false;
                break;
            }

            if (!BoundNodeFacts.IsAbruptStatement(body))
            {
                end ??= services.CreateEndLabel();
                body = new BoundBlockStatement([body, new BoundGotoStatement(end)]);
            }

            if (guard is not null)
                body = new BoundIfStatement(guard, body, null);

            var condition = new BoundIsPatternExpression(new BoundLocalAccess(source), pattern, booleanType);
            statements.Add(new BoundIfStatement(condition, body, null));
        }

        if (needsFallback)
            statements.Add(services.CreateFallback());
        if (end is not null)
            statements.Add(new BoundLabeledStatement(end, new BoundBlockStatement([])));
        if (result is not null)
            statements.Add(new BoundExpressionStatement(new BoundLocalAccess(result)));

        return statements;
    }

    private LocalSymbol Declare(List<BoundStatement> statements, string name, TypeSymbol type, BoundExpression? initializer)
    {
        var local = services.CreateLocal(name, type, initializer is null);
        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, initializer)]));
        return local;
    }

    private BoundStatement AssignResult(LocalSymbol result, BoundExpression value)
    {
        var converted = services.ConvertResult(value, result.Type);
        // A Never-returning call still has a value signature in emitted IL.
        // Preserve the typed store on its verifier-visible return edge.
        if (BoundNodeFacts.IsAbruptExpression(converted) && !IsNeverCall(converted))
            return new BoundExpressionStatement(converted);

        return new BoundAssignmentStatement(new BoundLocalAssignmentExpression(
            result, new BoundLocalAccess(result), converted, services.UnitType));
    }

    private static bool IsNeverCall(BoundExpression expression) => expression switch
    {
        BoundConversionExpression conversion => IsNeverCall(conversion.Expression),
        BoundParenthesizedExpression grouped => IsNeverCall(grouped.Expression),
        BoundRequiredResultExpression required => IsNeverCall(required.Operand),
        BoundInvocationExpression call => call.Method.ReturnType.IsNever(),
        _ => false
    };

    private static BoundStatement AsStatement(BoundExpression expression) => expression switch
    {
        BoundIfExpression branch => new BoundIfStatement(branch.Condition, AsStatement(branch.ThenBranch),
            branch.ElseBranch is { } alternative ? AsStatement(alternative) : null),
        BoundBlockExpression block => new BoundBlockStatement(block.Statements, block.LocalsToDispose, block.IntroduceILScope),
        BoundReturnExpression returned => new BoundReturnStatement(returned.Expression),
        BoundThrowExpression thrown => new BoundThrowStatement(thrown.Expression),
        BoundBreakExpression exit => new BoundBreakStatement(exit.TargetLabel),
        BoundContinueExpression next => new BoundContinueStatement(next.TargetLabel),
        BoundYieldExpression yielded => new BoundYieldStatement(yielded.Expression, yielded.ElementType, yielded.IteratorKind, yielded.Iteration),
        BoundAssignmentExpression assignment => new BoundAssignmentStatement(assignment),
        _ => new BoundExpressionStatement(expression)
    };
}
