using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// Preserve initializer evaluation order when a target restricts access to self.
internal readonly record struct DeferredFieldStores(BoundBlockStatement Evaluation, BoundBlockStatement Stores)
{
    internal static DeferredFieldStores Create(MethodSymbol constructor, IEnumerable<BoundAssignmentStatement> initializers)
    {
        var evaluation = ImmutableArray.CreateBuilder<BoundStatement>();
        var stores = ImmutableArray.CreateBuilder<BoundStatement>();
        foreach (var initializer in initializers)
        {
            var assignment = (BoundFieldAssignmentExpression)initializer.Expression;
            var local = new SourceLocalSymbol("<initializer>", assignment.Field.Type, false, constructor,
                constructor.ContainingType, constructor.ContainingNamespace, [], [], isImplicitlyDeclared: true);
            evaluation.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, assignment.Right)]));
            stores.Add(new BoundAssignmentStatement(new BoundFieldAssignmentExpression(
                assignment.Receiver, assignment.Field, new BoundLocalAccess(local), assignment.UnitType, assignment.RequiresReceiverAddress)));
        }
        return new DeferredFieldStores(new BoundBlockStatement(evaluation.ToImmutable()), new BoundBlockStatement(stores.ToImmutable()));
    }
}
