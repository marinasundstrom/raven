using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : PortableLoopLoweringServices
{
    private PortableLoopLowering PortableLoops => new(this, GetCompilation());

    LocalSymbol PortableLoopLoweringServices.Temporary(string name, TypeSymbol type, bool mutable)
        => CreateTempLocal(name, type, mutable);

    LabelSymbol PortableLoopLoweringServices.Label(string name) => CreateLabel(name);

    BoundExpression PortableLoopLoweringServices.Input(BoundExpression expression) => VisitExpression(expression)!;

    BoundStatement PortableLoopLoweringServices.Body(BoundStatement body, LabelSymbol end, LabelSymbol next)
        => Loops.VisitBody(body, end, next);

    BoundExpression PortableLoopLoweringServices.ConvertReceiver(BoundExpression receiver, TypeSymbol type)
        => ApplyConversionIfNeeded(receiver, type, GetCompilation());

    private bool CanLowerPortableFor(BoundForStatement node) => node.Iteration?.Kind switch
    {
        ForIterationKind.Array => _lowerPortableArrays && _containingSymbol.ContainingAssembly is SourceAssemblySymbol &&
            PortableLoopLowering.SupportsArray(node),
        ForIterationKind.Range => _lowerPortableRanges && _containingSymbol.ContainingAssembly is SourceAssemblySymbol &&
            PortableLoopLowering.SupportsRange(node),
        ForIterationKind.Generic => CanLowerScopedEnumeration(node),
        _ => false
    };

    // Materialize the iterator before scope-exit cleanup so enclosing use scopes retain their order.
    private bool CanLowerScopedEnumeration(BoundForStatement node)
    {
        if (_containingSymbol.ContainingAssembly is not SourceAssemblySymbol assembly)
            return false;

        var compilation = assembly.Compilation;
        var options = compilation.Options;
        return options.RuntimeDisposalContract is { UseExceptionHandling: false } &&
            options.RuntimeIterationContract is not null &&
            PortableLoopLowering.SupportsEnumeration(node) &&
            UseDisposalUtilities.SupportsUseDisposal(compilation, node.Iteration.GetEnumeratorMethod!.ReturnType, preferAsync: false);
    }

    BoundStatement LoopLoweringServices.ExpandFor(BoundForStatement node, LabelSymbol end, LabelSymbol next)
        => node.Iteration.Kind switch
        {
            ForIterationKind.Generic => PortableLoops.ExpandEnumeration(node, end, next, dispose: true),
            ForIterationKind.Range => PortableLoops.ExpandRange(node, end, next),
            _ => PortableLoops.ExpandArray(node, end, next)
        };

    // Late portable planning cannot introduce new resource lifetimes.
    internal static bool TryLowerPortableEnumeration(MethodSymbol owner, BoundForStatement node, out BoundStatement? result)
    {
        result = null;
        if (owner.ContainingAssembly is not SourceAssemblySymbol || !PortableLoopLowering.SupportsEnumeration(node))
            return false;

        var lowerer = CreateLowerer(owner);
        result = lowerer.PortableLoops.ExpandEnumeration(node, lowerer.CreateLabel("iterator_end"),
            lowerer.CreateLabel("iterator_continue"), dispose: false);
        return true;
    }
}
