namespace Raven.CodeAnalysis;

partial class BlockBinder : CommonTypeServices
{
    TypeSymbol CommonTypeServices.NumericType(SpecialType kind) => Compilation.GetSpecialType(kind);

    bool CommonTypeServices.CanAssign(TypeSymbol target, TypeSymbol source) => IsAssignable(target, source, out _);

    protected override bool TryInferBestCommonType(TypeSymbol left, TypeSymbol right, out TypeSymbol bestCommonType)
    {
        var inferred = CommonTypeBinding.Infer(this, left, right);
        bestCommonType = inferred ?? Compilation.ErrorTypeSymbol;
        return inferred is not null;
    }
}
