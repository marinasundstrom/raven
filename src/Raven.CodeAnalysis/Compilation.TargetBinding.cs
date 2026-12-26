namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal INamedTypeSymbol? InterpolationWriter => _target.RuntimeContract.InterpolationWriter(this);
    internal bool IsInterpolationTarget(ITypeSymbol? type, RefKind refKind = RefKind.None) =>
        (refKind == RefKind.None && IsInterpolationCapture(type)) ||
        (refKind is RefKind.None or RefKind.Ref or RefKind.In && IsInterpolationHandler(type));
    internal bool IsInterpolationHandler(ITypeSymbol? type) => _target.RuntimeContract.IsInterpolationHandler(type);
    internal bool IsInterpolationCapture(ITypeSymbol? target) => _target.RuntimeContract.IsInterpolationCapture(target);
    internal bool SupportsFunctionTypeMethods => _target.RuntimeContract.SupportsFunctionTypeMethods;
    internal bool SupportsFunctionReturnTypeProjection => _target.RuntimeContract.SupportsFunctionReturnTypeProjection;
    internal bool SupportsIntersectionTypes => _target.RuntimeContract.SupportsIntersectionTypes;
    internal INamedTypeSymbol? PatternCollection(INamedTypeSymbol input, bool keyed) => _target.RuntimeContract.PatternCollection(input, keyed);
    internal Targets.MapLiteralBinding? ResolveMapLiteral(INamedTypeSymbol target) => _target.RuntimeContract.ResolveMapLiteral(target);
    internal bool SupportsCharKeyword => _target.RuntimeContract.SupportsCharKeyword;

    internal (ITypeSymbol Type, INamedTypeSymbol? Definition) NormalizeResolvedTypeForTarget(
        ITypeSymbol type, INamedTypeSymbol? definition)
        => _target.RuntimeContract.NormalizeResolvedType(this, type, definition);

    internal ITypeSymbol GetPointerElementTypeForTarget(ITypeSymbol type)
        => _target.RuntimeContract.GetPointerElementType(this, type);

    internal INamedTypeSymbol? GetSourceMemberLookupType(INamedTypeSymbol type)
        => _target.RuntimeContract.GetSourceMemberLookupType(this, type);
}
