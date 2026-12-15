using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ConversionClassifierServices : UserDefinedConversionServices, NullableConversionServices
{
    bool UseGraphemeChar { get; }
    bool AllowArrayCovariance { get; }
    bool SupportsFunctionReturnTypeProjection { get; }
    string? ErasedValueCarrierMetadataName { get; }
    NamedTypeSymbol GetSpecialType(SpecialType specialType);
}

internal static class ConversionClassifier
{
    internal static Conversion Classify(ConversionClassifierServices host, TypeSymbol source, TypeSymbol destination,
        bool includeUserDefined, bool isChecked)
    {
        var result = ClassifyCore(host, StandardConversion.Unalias(source), StandardConversion.Unalias(destination),
            includeUserDefined, isChecked);
        return result.WithAlias(source.IsAlias || destination.IsAlias);
    }

    private static Conversion ClassifyCore(ConversionClassifierServices host, TypeSymbol source, TypeSymbol destination,
        bool includeUserDefined, bool isChecked)
    {
        if (host.UseGraphemeChar)
        {
            var from = (source.UnwrapLiteralType() ?? source).SpecialType;
            var to = (destination.UnwrapLiteralType() ?? destination).SpecialType;
            if (from != to && ((from == SpecialType.System_Char && NumericConversion.IsNumeric(to))
                || (to == SpecialType.System_Char && NumericConversion.IsNumeric(from))))
                return Conversion.None;
        }

        source = NullableConversion.NormalizeForClassification(source);
        destination = NullableConversion.NormalizeForClassification(destination);

        if (source.SpecialType is SpecialType.System_Unit &&
            destination.SpecialType is SpecialType.System_Void ||
            source.SpecialType is SpecialType.System_Void &&
            destination.SpecialType is SpecialType.System_Unit)
        {
            return new Conversion(isImplicit: true, isIdentity: true);
        }

        if (SymbolEqualityComparer.Default.Equals(source, destination))
            return new Conversion(isImplicit: true, isIdentity: true);

        // neoCLR's owned erased carrier is independent of Object boxing. Only the
        // selected core owner participates; similarly named application types do not.
        if (host.ErasedValueCarrierMetadataName is { } carrierName &&
            source is NamedTypeSymbol { IsValueType: true, Arity: 0 } carrier &&
            carrier.ToFullyQualifiedMetadataName() == carrierName &&
            carrier.ContainingAssembly is AssemblySymbol owner &&
            SymbolEqualityComparer.Default.Equals(owner,
                host.GetSpecialType(SpecialType.System_Object).ContainingAssembly) &&
            destination.SpecialType != SpecialType.System_Void &&
            destination.TypeKind is not (TypeKind.Error or TypeKind.Pointer) &&
            destination is not NamedTypeSymbol { IsRefLikeType: true })
            return new Conversion(isUnboxing: true);

        if (source is IntersectionTypeSymbol or StructuralUnionTypeSymbol || destination is IntersectionTypeSymbol or StructuralUnionTypeSymbol)
            return StructuralCompositionConversion.Classify(host, source, destination);

        if (ExpressionTreeTypes.TryGetDelegateType(destination, out var expressionTreeDelegate) &&
            source is NamedTypeSymbol sourceDelegate &&
            (sourceDelegate.TypeKind == TypeKind.Delegate || sourceDelegate.GetDelegateInvokeMethod() is not null) &&
            SymbolEqualityComparer.Default.Equals(sourceDelegate, expressionTreeDelegate))
        {
            return new Conversion(isImplicit: true, isReference: true);
        }

        if (source.ContainsErrorType() || destination.ContainsErrorType())
            return new Conversion(isImplicit: true, isIdentity: true);

        if (source is LiteralTypeSymbol litSrc && destination is LiteralTypeSymbol litDest)
            return Equals(litSrc.ConstantValue, litDest.ConstantValue)
                ? new Conversion(isImplicit: true, isIdentity: true)
                : Conversion.None;

        if (destination is LiteralTypeSymbol)
            return Conversion.None;

        if (source is LiteralTypeSymbol literal)
        {
            var underlying = literal.UnderlyingType.SpecialType;
            if (destination.TypeKind == TypeKind.Enum &&
                (NumericConversion.IsFixedIntegral(underlying) || underlying is SpecialType.System_IntPtr or SpecialType.System_UIntPtr) &&
                IsIntegerZero(literal.ConstantValue))
                return new Conversion(isImplicit: true, isNumeric: true);

            if (underlying == SpecialType.System_Int32 && NumericConversion.FitsInt32Constant(literal.ConstantValue, destination.SpecialType))
                return new Conversion(isImplicit: true, isNumeric: true);
        }

        if (destination.SpecialType == SpecialType.System_Threading_Tasks_Task && IsUnitTask(source) ||
            source.SpecialType == SpecialType.System_Threading_Tasks_Task && IsUnitTask(destination))
            return new Conversion(isImplicit: true, isIdentity: true);

        if (DiscriminatedUnionConversion.Classify(host, source, destination) is { } unionResult)
            return unionResult;

        var pointer = PointerConversion.Classify(source, destination);
        if (pointer.Exists)
            return pointer;

        if (source is ArrayTypeSymbol sourceArray && destination is ArrayTypeSymbol destinationArray)
            return ArrayConversion.Classify(host, sourceArray, destinationArray, host.AllowArrayCovariance);

        if (source.MetadataIdentityEquals(destination) &&
            !Conversion.IsNullable(source) &&
            !Conversion.IsNullable(destination))
        {
            return new Conversion(isImplicit: true, isIdentity: true);
        }

        if (source.TypeKind == TypeKind.Null)
        {
            if (destination.TypeKind == TypeKind.Nullable)
                return new Conversion(isImplicit: true, isReference: true);

            return Conversion.None;
        }

        if (source is NullableTypeSymbol || destination is NullableTypeSymbol)
        {
            var nullable = NullableConversion.Classify(host, source, destination, includeUserDefined);
            if (nullable.Exists)
                return nullable;
        }

        if (source.SpecialType == SpecialType.System_Void)
            return Conversion.None;

        if (SemanticFacts.MayBeRefLike(source) && destination.IsReferenceType)
            return Conversion.None;

        var boxing = BoxingConversion.Classify(source, destination, host.SupportsFunctionReturnTypeProjection);
        if (boxing.Exists)
            return boxing;

        var objType = host.GetSpecialType(SpecialType.System_Object);

        if (destination.MetadataIdentityEquals(objType))
        {
            if (source.MetadataIdentityEquals(objType))
            {
                return Conversion.None;
            }

            return new Conversion(
                isImplicit: true,
                isReference: !source.IsValueType,
                isBoxing: source.IsValueType);
        }

        if (source is LiteralTypeSymbol litSrc2)
            return host.ClassifyConversion(litSrc2.UnderlyingType, destination, includeUserDefined);

        if (ImplicitReferenceConversion.Exists(host, source, destination))
        {
            return new Conversion(isImplicit: true, isReference: true);
        }

        if (ExplicitReferenceConversion.Exists(source, destination))
        {
            return new Conversion(isImplicit: false, isReference: true);
        }

        // C#-style explicit enum conversions:
        // - enum -> any integral type
        // - any integral type -> enum
        // - enum -> enum
        // Treat them as explicit numeric conversions for ranking and diagnostics.
        if (source is NamedTypeSymbol sourceNamedEnum &&
            sourceNamedEnum.TypeKind == TypeKind.Enum &&
            (NumericConversion.IsFixedIntegral(destination.SpecialType) ||
             destination is NamedTypeSymbol { TypeKind: TypeKind.Enum }))
        {
            return new Conversion(isImplicit: false, isNumeric: true);
        }

        if (destination is NamedTypeSymbol destNamedEnum &&
            destNamedEnum.TypeKind == TypeKind.Enum &&
            NumericConversion.IsFixedIntegral(source.SpecialType))
        {
            return new Conversion(isImplicit: false, isNumeric: true);
        }

        var numeric = NumericConversion.Classify(source.SpecialType, destination.SpecialType);
        if (numeric.Exists)
            return numeric;

        if (includeUserDefined)
        {
            var span = SpanConversion.Classify(host, source, destination);
            if (span.Exists)
                return span;

            var userDefined = UserDefinedConversion.Classify(host, source, destination, isChecked);
            if (userDefined.Exists)
                return userDefined;
        }

        if (source.TryGetUnionCase() is { } unionCase &&
            !SymbolEqualityComparer.Default.Equals(source, unionCase.Union))
        {
            var unionConversion = host.ClassifyConversion(unionCase.Union, destination, includeUserDefined);
            if (unionConversion.Exists)
                return unionConversion;
        }

        return Conversion.None;
    }

    private static bool IsUnitTask(TypeSymbol type) =>
        type is NamedTypeSymbol
        {
            TypeKind: not TypeKind.Error,
            OriginalDefinition.SpecialType: SpecialType.System_Threading_Tasks_Task_T,
            TypeArguments: [{ SpecialType: SpecialType.System_Unit }]
        };

    private static bool IsIntegerZero(object? value) => value switch
    {
        sbyte n => n == 0,
        byte n => n == 0,
        short n => n == 0,
        ushort n => n == 0,
        int n => n == 0,
        uint n => n == 0,
        long n => n == 0,
        ulong n => n == 0,
        nint n => n == 0,
        nuint n => n == 0,
        _ => false
    };
}
