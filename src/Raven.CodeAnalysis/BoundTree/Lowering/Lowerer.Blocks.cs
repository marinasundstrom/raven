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

            if (statement is BoundLocalDeclarationStatement localDeclarationWithInitializer
                && TryRewriteObjectInitializerLocalDeclaration(localDeclarationWithInitializer, out var rewrittenObjectInitializerStatements))
            {
                statements.AddRange(rewrittenObjectInitializerStatements);
                continue;
            }

            if (statement is BoundLocalDeclarationStatement localDeclaration)
            {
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

    private bool TryRewriteObjectInitializerLocalDeclaration(
        BoundLocalDeclarationStatement localDeclaration,
        out ImmutableArray<BoundStatement> statements)
    {
        statements = ImmutableArray<BoundStatement>.Empty;
        var declarators = localDeclaration.Declarators.ToImmutableArray();

        if (localDeclaration.IsUsing || declarators.Length != 1)
            return false;

        var declarator = declarators[0];
        if (declarator.Initializer is not BoundObjectCreationExpression objectCreation || objectCreation.Initializer is null)
            return false;

        // Safe rewrite only when the declared local type matches the constructed instance type.
        // Otherwise we would lose access to members bound on the concrete receiver.
        if (!SymbolEqualityComparer.Default.Equals(declarator.Local.Type, objectCreation.Type))
            return false;

        objectCreation = (BoundObjectCreationExpression)base.VisitObjectCreationExpression(objectCreation)!;
        if (objectCreation.Initializer is null)
            return false;

        var instanceExpression = new BoundObjectCreationExpression(
            objectCreation.Constructor,
            objectCreation.Arguments,
            objectCreation.Receiver,
            initializer: null);

        var rewritten = ImmutableArray.CreateBuilder<BoundStatement>();
        rewritten.Add(new BoundLocalDeclarationStatement([
            new BoundVariableDeclarator(declarator.Local, instanceExpression)
        ]));

        var receiver = new BoundLocalAccess(declarator.Local);
        var compilation = GetCompilation();

        foreach (var entry in objectCreation.Initializer.Entries)
        {
            switch (entry)
            {
                case BoundObjectInitializerAssignmentEntry assignmentEntry:
                    rewritten.Add(LowerObjectInitializerAssignment(receiver, assignmentEntry, compilation));
                    break;
                case BoundObjectInitializerExpressionEntry expressionEntry:
                    rewritten.Add(LowerObjectInitializerContentEntry(receiver, expressionEntry, compilation));
                    break;
            }
        }

        statements = rewritten.ToImmutable();
        return true;
    }

    private ImmutableArray<BoundStatement> CreateDisposeStatements(BoundVariableDeclarator[] declarators)
    {
        if (declarators.Length == 0)
            return ImmutableArray<BoundStatement>.Empty;

        var lowering = new UseDeclarationLowering(GetCompilation(), DisposalMode());
        var builder = ImmutableArray.CreateBuilder<BoundStatement>(declarators.Length);
        for (var i = declarators.Length - 1; i >= 0; i--)
        {
            if (lowering.Cleanup(declarators[i]) is { } cleanup)
                builder.Add(cleanup);
        }
        return builder.ToImmutable();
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
