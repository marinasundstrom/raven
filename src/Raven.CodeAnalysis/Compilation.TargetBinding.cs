namespace Raven.CodeAnalysis;

public partial class Compilation : BinderRuntime
{
    CompilationSymbolLookup BinderRuntime.SymbolLookup => SymbolLookup;
    NamespaceLookupServices BinderRuntime.NamespaceLookup => this;
    void BinderRuntime.EnsureSourceExtensionScopeDeclared(NamespaceSymbol scope) => EnsureSourceExtensionScopeDeclared(scope);
    bool BinderRuntime.IsPreviousSubmissionAssembly(AssemblySymbol? assembly) => IsPreviousSubmissionAssembly(assembly);
    bool BinderRuntime.IsAccessible(Symbol symbol, Symbol? within, string? filePath)
        => AccessibilityUtilities.IsAccessible(symbol, within, filePath);

    internal NamedTypeSymbol? CommonResultError(NamedTypeSymbol carrier, TypeSymbol left, TypeSymbol right) =>
        _target.RuntimeContract.CommonResultError(this, carrier, left, right);

    internal TypeSymbol? SpanElement(TypeSymbol? type) => _target.RuntimeContract.SpanElement(type);
    internal TypeSymbol? StackSpan(TypeSymbol element) => _target.RuntimeContract.StackSpan(this, element);

    internal bool IsInterpolationTarget(TypeSymbol? type, RefKind refKind = RefKind.None) =>
        (refKind == RefKind.None && (type?.GetNonNullableType().SpecialType == SpecialType.System_String ||
            IsInterpolationCapture(type) || IsFormattableInterpolationTarget(type))) ||
        (refKind is RefKind.None or RefKind.Ref or RefKind.In && IsInterpolationHandler(type));
    internal bool IsFormattableInterpolationTarget(TypeSymbol? type) => _target.RuntimeContract.IsFormattableInterpolationTarget(type);

    internal bool PrefersInterpolationTarget(TypeSymbol left, TypeSymbol right)
    {
        left = left.GetNonNullableType();
        right = right.GetNonNullableType();
        var prefersHandler = IsInterpolationCapture(left) || IsInterpolationHandler(left);
        if (right.SpecialType == SpecialType.System_String)
            return prefersHandler;
        if (!IsFormattableInterpolationTarget(right))
            return false;
        return prefersHandler || left.SpecialType == SpecialType.System_String ||
            (IsFormattableInterpolationTarget(left) && left.TypeKind == TypeKind.Class && right.TypeKind == TypeKind.Interface);
    }

    internal bool IsInterpolationHandler(TypeSymbol? type) => _target.RuntimeContract.IsInterpolationHandler(type);
    internal bool IsInterpolationCapture(TypeSymbol? target) => _target.RuntimeContract.IsInterpolationCapture(target);
    internal NamedTypeSymbol? InterpolationWriter => _target.RuntimeContract.InterpolationWriter(this);
    internal NamedTypeSymbol? PatternCollection(NamedTypeSymbol input, bool keyed) => _target.RuntimeContract.PatternCollection(input, keyed);
    internal bool PreservesSequenceSlice(NamedTypeSymbol definition) => _target.RuntimeContract.PreservesSequenceSlice(definition);

    internal bool UsesDictionaryFactory(NamedTypeSymbol target) => _target.RuntimeContract.UsesDictionaryFactory(target);

    internal Targets.MapLiteralBinding? ResolveMapLiteral(NamedTypeSymbol target) => _target.RuntimeContract.ResolveMapLiteral(target);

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

    bool TypeBindingRuntime.HasNativeSelfContract => HasNativeSelfContract;
    NamedTypeSymbol? TypeBindingRuntime.ResolveRuntimeSelfType() => ResolveRuntimeSelfType();
    bool TypeBindingRuntime.SupportsFunctionReturnTypeProjection => SupportsFunctionReturnTypeProjection;
    bool TypeBindingRuntime.SupportsIntersectionTypes => SupportsIntersectionTypes;
    bool TypeBindingRuntime.UsesStructuralCompositions => UsesStructuralCompositions;
    TypeSymbol TypeBindingRuntime.CreateTuple((string? name, TypeSymbol type)[] elements) => CreateTupleTypeSymbol(elements);

    TypeSymbol? TypeBindingRuntime.CreateCarrierUnion(TypeSymbol[] types)
    {
        var definition = GetTypeByMetadataName($"System.Union`{types.Length}");
        return definition?.TypeParameters.Length == types.Length ? definition.Construct(types) : null;
    }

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
