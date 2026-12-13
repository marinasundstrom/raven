using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class YieldFromLowerer(MethodSymbol owner, TypeInferenceServices conversions) : BoundTreeRewriter
{
    private int _localCounter;

    internal static BoundBlockStatement Rewrite(MethodSymbol method, TypeInferenceServices services, BoundBlockStatement body)
        => (BoundBlockStatement)new YieldFromLowerer(method, services).VisitStatement(body)!;

    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;

    // Blocks already store immutable statements. Copy only on the first change.
    public override BoundNode? VisitBlockStatement(BoundBlockStatement node)
    {
        var statements = node.Statements.ToImmutableArray();
        ImmutableArray<BoundStatement>.Builder? changes = null;
        for (var i = 0; i < statements.Length; i++)
        {
            var statement = statements[i];
            var rewritten = VisitStatement(statement);
            if (!ReferenceEquals(statement, rewritten))
                (changes ??= statements.ToBuilder())[i] = rewritten;
        }
        return changes is null ? node
            : new BoundBlockStatement(changes.MoveToImmutable(), node.LocalsToDispose, node.IntroduceILScope);
    }

    public override BoundNode? VisitYieldStatement(BoundYieldStatement node)
        => node.Iteration is { } iteration
            ? CreateLoop(node.Expression, iteration, node.ElementType, node.IteratorKind)
            : base.VisitYieldStatement(node);

    public override BoundNode? VisitYieldExpression(BoundYieldExpression node)
    {
        if (node.Iteration is not { } iteration)
            return base.VisitYieldExpression(node);

        var loop = CreateLoop(node.Expression, iteration, node.ElementType, node.IteratorKind);
        var unit = node.Type!;
        return new BoundBlockExpression([loop, new BoundExpressionStatement(new BoundUnitExpression(unit))], unit);
    }

    private BoundForStatement CreateLoop(BoundExpression collection, ForIterationInfo iteration, TypeSymbol elementType, IteratorMethodKind kind)
    {
        var source = iteration.ElementType;
        var local = new SourceLocalSymbol($"<yieldFromElement>{_localCounter++}", source, false, owner,
            owner.ContainingType, owner.ContainingNamespace, [Location.None], []);
        BoundExpression value = new BoundLocalAccess(local);
        if (!SymbolEqualityComparer.Default.Equals(source, elementType))
            value = new BoundConversionExpression(value, elementType, conversions.ClassifyConversion(source, elementType, true));

        return new BoundForStatement(local, iteration, VisitExpression(collection)!, new BoundYieldStatement(value, elementType, kind));
    }
}
