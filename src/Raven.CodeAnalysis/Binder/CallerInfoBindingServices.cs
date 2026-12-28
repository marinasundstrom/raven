namespace Raven.CodeAnalysis;

internal interface CallerInfoBindingServices
{
    CallerInfoValidationServices Types { get; }
    Symbol? Caller { get; }
    bool AcceptsArray(TypeSymbol type, BoundExpression value);
    BoundExpression Apply(BoundExpression value, TypeSymbol type, Conversion conversion);
}
