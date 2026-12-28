namespace Raven.CodeAnalysis.CodeGen;

// A property getter must return the value stored in the property metadata.
internal static class UnitReturn
{
    internal static bool IsGetter(MethodSymbol method)
        => method.MethodKind == MethodKind.PropertyGet && method.ReturnType.SpecialType == SpecialType.System_Unit;

    internal static bool UsesVoid(MethodSymbol method)
        => method.MethodKind != MethodKind.PropertyGet && method.ReturnType.SpecialType == SpecialType.System_Unit;
}
