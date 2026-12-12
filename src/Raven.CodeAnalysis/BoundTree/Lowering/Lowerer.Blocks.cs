using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitBlockStatement(BoundBlockStatement node)
    {
        var statements = new List<BoundStatement>();
        var propagation = new PropagationStatements(this, this);
        var compilation = GetCompilation();
        var options = compilation.Options;

        foreach (var statement in node.Statements)
        {
            if (propagation.TryAppendDiscard(statement, statements))
                continue;

            if (statement is BoundLocalDeclarationStatement localDeclaration)
            {
                if (!ObjectCreation.TryAppendLocal(localDeclaration, statements))
                    propagation.AppendDeclaration(localDeclaration, statements);
                continue;
            }

            if (statement is BoundExpressionStatement expressionStatement)
            {
                propagation.AppendExpression(expressionStatement, statements, options.RuntimePropagationContract is not null);
                continue;
            }

            statements.Add((BoundStatement)VisitStatement(statement));
        }

        var loweredStatements = statements.ToImmutableArray();
        if (options.RuntimeDisposalContract is { UseExceptionHandling: false })
            return new BoundBlockStatement(loweredStatements, node.LocalsToDispose, node.IntroduceILScope);

        var scope = new UseDeclarationLowering(compilation, DisposalMode()).Rewrite(loweredStatements, node.LocalsToDispose);
        return new BoundBlockStatement(scope.Statements, scope.LocalsToDispose, node.IntroduceILScope);
    }

    private UseDisposalMode DisposalMode() => _containingSymbol switch
    {
        LambdaSymbol { IsAsync: true } or MethodSymbol { IsAsync: true } => UseDisposalMode.Blocking,
        _ => UseDisposalMode.Synchronous
    };

    public override BoundNode? VisitIfStatement(BoundIfStatement node)
    {
        if (RewritePropagatingInitializer(node.Condition) is { } propagation)
        {
            propagation.Statements.Add(new BoundIfStatement(propagation.SuccessExpression, node.ThenNode, node.ElseNode));
            return VisitBlockStatement(new BoundBlockStatement(propagation.Statements));
        }

        var condition = (BoundExpression)VisitExpression(node.Condition)!;
        var thenStatement = (BoundStatement)VisitStatement(node.ThenNode);
        var elseStatement = node.ElseNode is null ? null : (BoundStatement)VisitStatement(node.ElseNode);

        if (elseStatement is null)
        {
            var endLabel = CreateLabel("if_end");
            return new BoundBlockStatement([
                new BoundConditionalGotoStatement(endLabel, condition, jumpIfTrue: false),
                thenStatement,
                CreateLabelStatement(endLabel),
            ]);
        }
        else
        {
            var elseLabel = CreateLabel("if_else");
            var endLabel = CreateLabel("if_end");
            return new BoundBlockStatement([
                new BoundConditionalGotoStatement(elseLabel, condition, jumpIfTrue: false),
                thenStatement,
                new BoundGotoStatement(endLabel),
                new BoundLabeledStatement(elseLabel, elseStatement),
                CreateLabelStatement(endLabel),
            ]);
        }
    }
}
