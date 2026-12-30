using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface BlockLoweringServices : PropagationInitializerServices
{
    LabelSymbol CreateBranchLabel(string prefix);
}

internal readonly struct BlockLowering(BoundTreeRewriter visitor, BlockLoweringServices services)
{
    internal BoundBlockStatement Lower(BoundBlockStatement node, ObjectCreationLowering creation,
        UseDeclarationLowering disposal, bool usesPropagationContract, bool useExceptionHandling)
    {
        var input = node.Statements.ToImmutableArray();
        if (input.IsEmpty)
            return node;

        var statements = new List<BoundStatement>(input.Length);
        var propagation = new PropagationStatements(visitor, services);
        var unchanged = true;
        for (var i = 0; i < input.Length; i++)
        {
            var statement = input[i];
            if (propagation.TryAppendDiscard(statement, statements))
            {
                unchanged = false;
                continue;
            }

            switch (statement)
            {
                case BoundLocalDeclarationStatement declaration:
                    if (!creation.TryAppendLocal(declaration, statements))
                        propagation.AppendDeclaration(declaration, statements);
                    // An unchanged use declaration can still introduce a cleanup scope.
                    if (useExceptionHandling && declaration.IsUsing)
                        unchanged = false;
                    break;
                case BoundExpressionStatement expression:
                    propagation.AppendExpression(expression, statements, usesPropagationContract);
                    break;
                default:
                    statements.Add(visitor.VisitStatement(statement));
                    break;
            }

            unchanged = unchanged && statements.Count == i + 1 && ReferenceEquals(statement, statements[i]);
        }

        if (unchanged)
            return node;

        if (!useExceptionHandling)
            return new BoundBlockStatement(statements, node.LocalsToDispose, node.IntroduceILScope);

        var scope = disposal.Rewrite(statements.ToImmutableArray(), node.LocalsToDispose);
        return new BoundBlockStatement(scope.Statements, scope.LocalsToDispose, node.IntroduceILScope);
    }

    internal BoundNode? LowerIf(BoundIfStatement node)
    {
        if (new PropagationInitializers(visitor, services).Rewrite(node.Condition) is { } propagation)
        {
            propagation.Statements.Add(new BoundIfStatement(propagation.SuccessExpression, node.ThenNode, node.ElseNode));
            return visitor.VisitBlockStatement(new BoundBlockStatement(propagation.Statements));
        }

        var condition = visitor.VisitExpression(node.Condition)!;
        var thenStatement = visitor.VisitStatement(node.ThenNode);
        if (node.ElseNode is null)
        {
            var end = services.CreateBranchLabel("if_end");
            return new BoundBlockStatement([
                new BoundConditionalGotoStatement(end, condition, jumpIfTrue: false),
                thenStatement,
                Mark(end)
            ]);
        }

        var elseStatement = visitor.VisitStatement(node.ElseNode);
        var alternative = services.CreateBranchLabel("if_else");
        var done = services.CreateBranchLabel("if_end");
        return new BoundBlockStatement([
            new BoundConditionalGotoStatement(alternative, condition, jumpIfTrue: false),
            thenStatement,
            new BoundGotoStatement(done),
            new BoundLabeledStatement(alternative, elseStatement),
            Mark(done)
        ]);
    }

    private static BoundStatement Mark(LabelSymbol label)
        => new BoundLabeledStatement(label, new BoundBlockStatement(ImmutableArray<BoundStatement>.Empty));
}
