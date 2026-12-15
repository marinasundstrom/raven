using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class IteratorLocalStorage(SynthesizedIteratorTypeSymbol machine, MethodSymbol owner, TypeSymbol unitType) : BoundTreeWalker
{
    internal SourceLocalSymbol CreateTemp(string nameHint, TypeSymbol type)
    {
        var local = new SourceLocalSymbol($"<{nameHint}>__iterator_{machine.HoistedLocalCount}", type,
            true, owner, machine, machine.ContainingNamespace, [Location.None], []);
        GetOrAdd(local);
        return local;
    }

    private SourceFieldSymbol GetOrAdd(LocalSymbol local)
    {
        if (machine.TryGetHoistedLocalField(local, out var field))
            return field;

        var type = local.Type ?? machine.Services.ErrorTypeSymbol;
        return machine.AddHoistedLocal($"_local{machine.HoistedLocalCount}", type, local);
    }

    internal BoundFieldAccess Access(LocalSymbol local) => new(GetOrAdd(local));

    internal BoundAssignmentStatement Assign(LocalSymbol local, BoundExpression value) =>
        new(new BoundFieldAssignmentExpression(new BoundSelfExpression(machine), GetOrAdd(local), value, unitType));

    private void TrackAccess(LocalSymbol local)
    {
        // Outer locals live in the shared closure, not in new iterator fields.
        if (machine.IteratorMethod is SourceLambdaSymbol lambda)
        {
            foreach (var capture in lambda.CapturedVariables)
                if (SymbolEqualityComparer.Default.Equals(capture, local))
                    return;
        }

        GetOrAdd(local);
    }

    // Nested callables manage their own storage.
    public override void VisitFunctionExpression(BoundFunctionExpression node) { }

    public override void VisitFunctionStatement(BoundFunctionStatement node) { }

    public override void VisitLocalDeclarationStatement(BoundLocalDeclarationStatement node)
    {
        foreach (var declarator in node.Declarators)
            GetOrAdd(declarator.Local);

        base.VisitLocalDeclarationStatement(node);
    }

    public override void VisitLocalAccess(BoundLocalAccess node)
    {
        TrackAccess(node.Local);
        base.VisitLocalAccess(node);
    }

    public override void VisitVariableExpression(BoundVariableExpression node)
    {
        TrackAccess(node.Variable);
        base.VisitVariableExpression(node);
    }

    public override void VisitLocalAssignmentExpression(BoundLocalAssignmentExpression node)
    {
        TrackAccess(node.Local);
        base.VisitLocalAssignmentExpression(node);
    }

    public override void VisitForStatement(BoundForStatement node)
    {
        if (node.Local is { } local)
            GetOrAdd(local);

        base.VisitForStatement(node);
    }
}
