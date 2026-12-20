using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : PortableLoopLoweringServices
{
    private PortableLoopLowering PortableLoops => new(this, _context.Operators);

    LocalSymbol PortableLoopLoweringServices.Temporary(string name, TypeSymbol type, bool mutable)
        => CreateTempLocal(name, type, mutable);

    LabelSymbol PortableLoopLoweringServices.Label(string name) => CreateLabel(name);

    BoundExpression PortableLoopLoweringServices.Input(BoundExpression expression) => VisitExpression(expression)!;

    BoundStatement PortableLoopLoweringServices.Body(BoundStatement body, LabelSymbol end, LabelSymbol next)
        => Loops.VisitBody(body, end, next);

    BoundExpression PortableLoopLoweringServices.ConvertReceiver(BoundExpression receiver, TypeSymbol type)
        => ApplyConversionIfNeeded(receiver, type, _context.Operators);

    private bool CanLowerPortableFor(BoundForStatement node) =>
        node.Iteration?.Kind switch
        {
            ForIterationKind.Array => _lowerPortableArrays && PortableLoopLowering.SupportsArray(node),
            ForIterationKind.Range => _lowerPortableRanges && PortableLoopLowering.SupportsRange(node),
            // Materialize the iterator before scope-exit cleanup so enclosing use scopes retain their order.
            ForIterationKind.Generic => _context.DisposalContract is { UseExceptionHandling: false } &&
                _context.HasIterationContract && PortableLoopLowering.SupportsEnumeration(node) &&
                UseDisposalUtilities.SupportsUseDisposal(_context, node.Iteration.GetEnumeratorMethod!.ReturnType, preferAsync: false),
            _ => false
        };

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
        if (owner.ContainingAssembly is not SourceAssemblySymbol { Services: LoweringContext context } || !PortableLoopLowering.SupportsEnumeration(node))
            return false;

        var lowerer = new Lowerer(owner, context, context.LoweringTrace);
        result = lowerer.PortableLoops.ExpandEnumeration(node, lowerer.CreateLabel("iterator_end"),
            lowerer.CreateLabel("iterator_continue"), dispose: false);
        return true;
    }
}
