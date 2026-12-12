namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : InvocationLoweringServices
{
    public override BoundNode? VisitInvocationExpression(BoundInvocationExpression node) =>
        new InvocationLowering(this, this).Lower(node);

    TypeSymbol InvocationLoweringServices.UnitType => GetCompilation().UnitTypeSymbol;
    TypeSymbol InvocationLoweringServices.ErrorType => GetCompilation().ErrorTypeSymbol;
    Symbol InvocationLoweringServices.Owner => _containingSymbol;
    ILoweringTraceSink? InvocationLoweringServices.Trace => _loweringTrace;

    LocalSymbol InvocationLoweringServices.Temporary(string name, TypeSymbol type) =>
        CreateTempLocal(name, type, isMutable: false);
}
