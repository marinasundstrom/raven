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

    private PropagateLowering? RewritePropagatingInitializer(BoundExpression? expression)
        => new PropagationInitializers(this, this).Rewrite(expression);

    TypeSymbol PropagationInitializerServices.UnitType => GetCompilation().UnitTypeSymbol;

    PropagateLowering? PropagationInitializerServices.RewritePropagation(BoundPropagateExpression node)
        => RewritePropagateExpression(node);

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
