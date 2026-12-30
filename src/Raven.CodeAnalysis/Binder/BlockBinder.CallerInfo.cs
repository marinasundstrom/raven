namespace Raven.CodeAnalysis;

partial class BlockBinder : CallerInfoBindingServices
{
    CallerInfoValidationServices CallerInfoBindingServices.Types => Compilation;

    Symbol? CallerInfoBindingServices.Caller => ContainingSymbol;

    bool CallerInfoBindingServices.AcceptsArray(TypeSymbol type, BoundExpression value) =>
        TryClassifyParameterArgument(type, value, out _, out _);

    BoundExpression CallerInfoBindingServices.Apply(BoundExpression value, TypeSymbol type, Conversion conversion) =>
        ApplyConversion(value, type, conversion);
}
