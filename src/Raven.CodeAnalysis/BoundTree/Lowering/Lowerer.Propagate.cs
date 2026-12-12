using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : PropagationInitializerServices
{
    public override BoundNode? VisitPropagateExpression(BoundPropagateExpression node)
    {
        var lowering = RewritePropagateExpression(node);
        if (lowering is null)
            return node;

        lowering.Statements.Add(new BoundExpressionStatement(lowering.SuccessExpression));
        return new BoundBlockExpression(lowering.Statements, GetCompilation().UnitTypeSymbol);
    }

    public override BoundNode? VisitAssignmentStatement(BoundAssignmentStatement node)
    {
        if (node.Expression is BoundIndexerAssignmentExpression { Left: { } access } indexer && access.Captures.Any())
        {
            var target = new BoundIndexerAccessExpression(access.Receiver, access.Arguments, access.Indexer);
            var indexerAssignment = new BoundIndexerAssignmentExpression(target, indexer.Right, indexer.UnitType);
            return VisitStatement(new BoundBlockStatement(access.Captures.Append(new BoundAssignmentStatement(indexerAssignment))));
        }

        // A local target has no receiver or index evaluation to preserve before
        // the right-hand side. Keep residual returns outside its assignment.
        if (node.Expression is BoundLocalAssignmentExpression assignment
            && RewritePropagatingInitializer(assignment.Right) is { } lowering)
        {
            lowering.Statements.Add(new BoundAssignmentStatement(
                new BoundLocalAssignmentExpression(assignment.Local, assignment.Left,
                    lowering.SuccessExpression, assignment.UnitType)));
            return new BoundBlockStatement(lowering.Statements);
        }

        return base.VisitAssignmentStatement(node);
    }

    private bool TryRewritePropagateLocalDeclaration(BoundLocalDeclarationStatement node, out List<BoundStatement> statements)
    {
        statements = new List<BoundStatement>();
        var changed = false;
        var declarators = ImmutableArray.CreateBuilder<BoundVariableDeclarator>();

        foreach (var declarator in node.Declarators)
        {
            if (RewritePropagatingInitializer(declarator.Initializer) is { } lowering)
            {
                if (declarators.Count > 0)
                {
                    statements.Add(new BoundLocalDeclarationStatement(declarators.ToImmutable(), node.IsUsing));
                    declarators.Clear();
                }

                statements.AddRange(lowering.Statements);
                statements.Add(new BoundLocalDeclarationStatement(
                    ImmutableArray.Create(new BoundVariableDeclarator(declarator.Local, lowering.SuccessExpression)),
                    node.IsUsing));
                changed = true;
                continue;
            }

            var initializer = VisitExpression(declarator.Initializer) ?? declarator.Initializer;
            if (!ReferenceEquals(initializer, declarator.Initializer))
                changed = true;

            declarators.Add(ReferenceEquals(initializer, declarator.Initializer)
                ? declarator
                : new BoundVariableDeclarator(declarator.Local, initializer));
        }

        if (!changed)
            return false;

        if (declarators.Count > 0)
            statements.Add(new BoundLocalDeclarationStatement(declarators.ToImmutable(), node.IsUsing));

        return true;
    }

    private PropagateLowering? RewritePropagatingInitializer(BoundExpression? expression)
        => new PropagationInitializers(this, this).Rewrite(expression);

    TypeSymbol PropagationInitializerServices.UnitType => GetCompilation().UnitTypeSymbol;

    PropagateLowering? PropagationInitializerServices.RewritePropagation(BoundPropagateExpression node)
        => RewritePropagateExpression(node);

    private bool TryRewritePropagateExpressionStatement(BoundExpressionStatement node, out List<BoundStatement> statements)
    {
        statements = new List<BoundStatement>();

        if (node.Expression is not BoundPropagateExpression propagate)
        {
            if (RewritePropagatingInitializer(node.Expression) is { } nested)
            {
                statements.AddRange(nested.Statements);
                statements.Add(new BoundExpressionStatement(nested.SuccessExpression));
                return true;
            }
            var expression = VisitExpression(node.Expression) ?? node.Expression;
            if (ReferenceEquals(expression, node.Expression))
                return false;

            statements.Add(new BoundExpressionStatement(expression));
            return true;
        }

        var lowering = RewritePropagateExpression(propagate);
        if (lowering is null)
            return false;

        statements.AddRange(lowering.Statements);
        // A target Void payload has a logical value, but an unused propagation result
        // must not load storage when codegen treats its expression type as no-result.
        if (GetCompilation().Options.RuntimePropagationContract is null
            || lowering.SuccessExpression.Type?.SpecialType != SpecialType.System_Void)
            statements.Add(new BoundExpressionStatement(lowering.SuccessExpression));
        return true;
    }

    private PropagateLowering? RewritePropagateExpression(BoundPropagateExpression propagate)
    {
        var compilation = GetCompilation();
        return new PropagationRewriter(this, this, compilation.GetSpecialType(SpecialType.System_Unit),
            compilation.GetSpecialType(SpecialType.System_Exception), compilation.Options.RuntimePropagationContract is null)
            .Rewrite(propagate);
    }

    LocalSymbol PropagationServices.CreateLocal(string name, TypeSymbol type, bool isMutable)
        => CreateTempLocal(name, type, isMutable);

    Conversion PropagationServices.Classify(TypeSymbol source, TypeSymbol target, bool includeUserDefined)
        => GetCompilation().ClassifyConversion(source, target, includeUserDefined);

    BoundExpression PropagationServices.ConvertIfNeeded(BoundExpression expression, TypeSymbol target)
        => ApplyConversionIfNeeded(expression, target, GetCompilation());
}
