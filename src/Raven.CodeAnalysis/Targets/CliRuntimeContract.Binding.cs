namespace Raven.CodeAnalysis.Targets;

internal abstract partial class CliRuntimeContract
{
    internal virtual NamedTypeSymbol? CommonResultError(RuntimeContractServices compilation, NamedTypeSymbol carrier,
        TypeSymbol left, TypeSymbol right) => null;

    internal virtual TypeSymbol? SpanElement(TypeSymbol? type)
        => type is NamedTypeSymbol { Name: "Span" or "ReadOnlySpan", TypeArguments.Length: 1 } named &&
            named.ContainingNamespace?.ToDisplayString() == "System" ? named.TypeArguments[0] : null;

    internal virtual TypeSymbol? StackSpan(RuntimeContractServices compilation, TypeSymbol element)
        => compilation.GetTypeByMetadataName("System.Span`1")?.Construct(element);

    internal virtual LockMethods? ResolveLockMethods(RuntimeContractServices compilation)
        => LockMethods.Resolve(compilation.GetTypeByMetadataName("System.Threading.Monitor"));

    internal virtual (string Exposed, string Implementation) DefaultItemCollectionTypes
        => ("System.Collections.Generic.List`1", "System.Collections.Generic.List`1");

    internal virtual (string Exposed, string Implementation) DefaultKeyedCollectionTypes
        => ("System.Collections.Generic.Dictionary`2", "System.Collections.Generic.Dictionary`2");

    // Language availability is separate from runtime representation. Defaults
    // preserve .NET; concrete targets opt into exclusive language capabilities.
    internal virtual bool SupportsRuntimeAsync(RuntimeContractServices compilation)
    {
        var objectType = compilation.GetSpecialType(SpecialType.System_Object);
        if (objectType.TypeKind == TypeKind.Error)
            return false;

        var helpers = compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.AsyncHelpers");
        return helpers is { TypeKind: TypeKind.Class, IsStatic: true } &&
            SymbolEqualityComparer.Default.Equals(objectType.ContainingAssembly, helpers.ContainingAssembly) &&
            helpers.GetMembers("HandleAsyncEntryPoint").OfType<MethodSymbol>()
                .Any(static method => method.IsStatic && method.Arity == 0 && method.Parameters.Length == 1);
    }

    internal virtual bool SupportsCovariantMethodReturns(RuntimeContractServices compilation)
        => compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.RuntimeFeature")?
            .GetMembers("CovariantReturnsOfClasses").Any() == true &&
           compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.PreserveBaseOverridesAttribute")?
               .Constructors.Any(method => !method.IsStatic && method.Parameters.IsEmpty) == true;

    internal virtual bool IsFormattableInterpolationTarget(TypeSymbol? type) => false;
    internal virtual bool IsInterpolationHandler(TypeSymbol? type) => false;
    internal virtual bool IsInterpolationCapture(TypeSymbol? target) => false;
    internal virtual NamedTypeSymbol? InterpolationWriter(RuntimeContractServices compilation) => null;
    internal virtual bool SupportsFunctionTypeMethods => false;
    internal virtual string? ErasedValueCarrierMetadataName => null;

    internal virtual bool SupportsFunctionReturnTypeProjection => false;
    internal virtual bool SupportsIntersectionTypes => false;
    internal virtual NamedTypeSymbol? PatternCollection(NamedTypeSymbol input, bool keyed) => null;
    internal virtual bool PreservesSequenceSlice(NamedTypeSymbol definition) => false;

    internal virtual bool UsesDictionaryFactory(NamedTypeSymbol target) => false;

    internal virtual MapLiteralBinding? ResolveMapLiteral(NamedTypeSymbol target) => null;
    internal virtual bool SupportsCharKeyword => true;
    protected virtual string CharacterMetadataName => "System.Char";

    // The binder owns lookup, failures and diagnostics. Target normalization
    // receives only successful semantic results, never syntax or binder state.
    internal virtual (TypeSymbol Type, NamedTypeSymbol? Definition) NormalizeResolvedType(
        RuntimeContractServices compilation, TypeSymbol type, NamedTypeSymbol? definition)
    {
        if (type.SpecialType == SpecialType.System_Void && Options.RuntimeUnitContract is { MapClrVoidToUnit: true })
            type = compilation.GetSpecialType(SpecialType.System_Unit);
        return (type, definition);
    }

    internal virtual NamedTypeSymbol? GetNullableValueMemberLookupType(RuntimeContractServices compilation, TypeSymbol type, string memberName) => null;

    internal virtual TypeSymbol GetPointerElementType(RuntimeContractServices compilation, TypeSymbol type) => type;

    // Source declaration shells have already been established by the binder.
    internal virtual NamedTypeSymbol? GetSourceMemberLookupType(RuntimeContractServices compilation, NamedTypeSymbol type) => type;
}
