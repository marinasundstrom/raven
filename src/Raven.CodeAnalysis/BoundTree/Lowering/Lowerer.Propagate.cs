using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : PropagationInitializerServices
{
    public override BoundNode? VisitPropagateExpression(BoundPropagateExpression node)
    {
        var lowering = RewritePropagateExpression(node);
        if (lowering is null)
            return node;

        lowering.Statements.Add(new BoundExpressionStatement(lowering.SuccessExpression));
        return new BoundBlockExpression(lowering.Statements, _context.UnitTypeSymbol);
    }

    public override BoundNode? VisitAssignmentStatement(BoundAssignmentStatement node)
    {
        switch (node.Expression)
        {
            case BoundIndexerAssignmentExpression indexer:
                var access = indexer.Left;
                var captures = access.Captures.ToImmutableArray();
                if (captures.IsEmpty)
                    break;

                var target = new BoundIndexerAccessExpression(access.Receiver, access.Arguments, access.Indexer);
                var write = new BoundIndexerAssignmentExpression(target, indexer.Right, indexer.UnitType);
                return VisitStatement(new BoundBlockStatement(captures.Add(new BoundAssignmentStatement(write))));

            // A local target has no receiver or index to evaluate before the right-hand side.
            case BoundLocalAssignmentExpression assignment
                when new PropagationInitializers(this, this).Rewrite(assignment.Right) is { } lowering:
                lowering.Statements.Add(new BoundAssignmentStatement(
                    new BoundLocalAssignmentExpression(assignment.Local, assignment.LocalAccess,
                        lowering.SuccessExpression, assignment.UnitType)));
                return new BoundBlockStatement(lowering.Statements);
        }

        return base.VisitAssignmentStatement(node);
    }

    TypeSymbol PropagationInitializerServices.UnitType => _context.UnitTypeSymbol;

    PropagateLowering? PropagationInitializerServices.RewritePropagation(BoundPropagateExpression node)
        => RewritePropagateExpression(node);

    private PropagateLowering? RewritePropagateExpression(BoundPropagateExpression propagate)
    {
        return new PropagationRewriter(this, this, _context.GetSpecialType(SpecialType.System_Unit),
            _context.GetSpecialType(SpecialType.System_Exception), !_context.HasPropagationContract)
            .Rewrite(propagate);
    }

    LocalSymbol PropagationServices.CreateLocal(string name, TypeSymbol type, bool isMutable)
        => CreateTempLocal(name, type, isMutable);

    Conversion PropagationServices.Classify(TypeSymbol source, TypeSymbol target, bool includeUserDefined)
        => _context.Operators.ClassifyConversion(source, target, includeUserDefined);

    BoundExpression PropagationServices.ConvertIfNeeded(BoundExpression expression, TypeSymbol target)
        => ApplyConversionIfNeeded(expression, target, _context.Operators);
}
