namespace Raven.CodeAnalysis;

public partial class Compilation : TypeBindingServices
{
    private Targets.LockMethods? _lockMethods;

    internal Targets.LockMethods? GetLockMethods()
    {
        if (System.Threading.Volatile.Read(ref _lockMethods) is { } cached)
            return cached;

        // Only cache successful resolution, scoped to this compilation.
        var methods = _target.RuntimeContract.ResolveLockMethods(this);
        return methods is null ? null : System.Threading.Interlocked.CompareExchange(ref _lockMethods, methods, null) ?? methods;
    }

    internal (string Exposed, string Implementation) DefaultItemCollectionTypes
        => _target.RuntimeContract.DefaultItemCollectionTypes;

    internal (string Exposed, string Implementation) DefaultKeyedCollectionTypes
        => _target.RuntimeContract.DefaultKeyedCollectionTypes;

    internal bool SupportsCovariantMethodReturns => _target.RuntimeContract.SupportsCovariantMethodReturns(this);

    internal bool SupportsFunctionTypeMethods => _target.RuntimeContract.SupportsFunctionTypeMethods;
    internal bool SupportsFunctionReturnTypeProjection => _target.RuntimeContract.SupportsFunctionReturnTypeProjection;
    internal bool SupportsIntersectionTypes => _target.RuntimeContract.SupportsIntersectionTypes;
    bool TypeSyntaxLookupServices.SupportsCharKeyword => _target.RuntimeContract.SupportsCharKeyword;

    bool TypeBindingServices.AllowNullableValueTypes => Options.AllowNullableValueTypes;

    (TypeSymbol Type, NamedTypeSymbol? Definition) TypeBindingServices.NormalizeResolvedTypeForTarget(
        TypeSymbol type, NamedTypeSymbol? definition)
        => _target.RuntimeContract.NormalizeResolvedType(this, type, definition);

    internal NamedTypeSymbol? GetNullableValueMemberLookupType(TypeSymbol type, string memberName)
        => _target.RuntimeContract.GetNullableValueMemberLookupType(this, type, memberName);

    TypeSymbol ElementTypeServices.CreatePointerTypeForTarget(TypeSymbol elementType)
        => CreatePointerTypeForTarget(elementType);

    internal TypeSymbol CreatePointerTypeForTarget(TypeSymbol elementType)
        => CreatePointerTypeSymbol(_target.RuntimeContract.GetPointerElementType(this, elementType));

    internal NamedTypeSymbol? GetSourceMemberLookupType(NamedTypeSymbol type)
        => _target.RuntimeContract.GetSourceMemberLookupType(this, type);
}
