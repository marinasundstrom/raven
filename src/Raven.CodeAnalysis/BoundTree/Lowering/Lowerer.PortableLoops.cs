using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface PortableLoopContext : UseLoweringServices
{
    BinaryOperatorServices Operators { get; }
    bool HasIterationContract { get; }
    ILoweringTraceSink? LoweringTrace { get; }
}

internal sealed partial class Lowerer : PortableLoopLoweringServices
{
    private PortableLoopLowering PortableLoops => new(this, ((PortableLoopContext)_types).Operators);

    LocalSymbol PortableLoopLoweringServices.Temporary(string name, TypeSymbol type, bool mutable)
        => CreateTempLocal(name, type, mutable);

    LabelSymbol PortableLoopLoweringServices.Label(string name) => CreateLabel(name);

    BoundExpression PortableLoopLoweringServices.Input(BoundExpression expression) => VisitExpression(expression)!;

    BoundStatement PortableLoopLoweringServices.Body(BoundStatement body, LabelSymbol end, LabelSymbol next)
        => Loops.VisitBody(body, end, next);

    BoundExpression PortableLoopLoweringServices.ConvertReceiver(BoundExpression receiver, TypeSymbol type)
        => ApplyConversionIfNeeded(receiver, type, ((PortableLoopContext)_types).Operators);

    private bool CanLowerPortableFor(BoundForStatement node) =>
        _types is PortableLoopContext context && node.Iteration?.Kind switch
        {
            ForIterationKind.Array => _lowerPortableArrays && PortableLoopLowering.SupportsArray(node),
            ForIterationKind.Range => _lowerPortableRanges && PortableLoopLowering.SupportsRange(node),
            // Materialize the iterator before scope-exit cleanup so enclosing use scopes retain their order.
            ForIterationKind.Generic => context.DisposalContract is { UseExceptionHandling: false } &&
                context.HasIterationContract && PortableLoopLowering.SupportsEnumeration(node) &&
                UseDisposalUtilities.SupportsUseDisposal(context, node.Iteration.GetEnumeratorMethod!.ReturnType, preferAsync: false),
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
        if (owner.ContainingAssembly is not SourceAssemblySymbol { Services: PortableLoopContext context } || !PortableLoopLowering.SupportsEnumeration(node))
            return false;

        var lowerer = new Lowerer(owner, context, context.LoweringTrace);
        result = lowerer.PortableLoops.ExpandEnumeration(node, lowerer.CreateLabel("iterator_end"),
            lowerer.CreateLabel("iterator_continue"), dispose: false);
        return true;
    }
}
