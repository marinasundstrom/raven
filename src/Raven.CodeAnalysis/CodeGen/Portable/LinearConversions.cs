using Kind = Raven.CodeAnalysis.CodeGen.Portable.LinearConversionKind;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearConversions(LinearBodyTypes types, LinearBodyMembers members, CompilationConversionServices context)
{
    private bool Supports(TypeSymbol type) =>
        types.TryType(type, false, out var storage) && types.Capabilities?.Allows(storage) == true;

    private bool UsesReferenceStorage(TypeSymbol type) =>
        type.IsReferenceType || type is StructuralUnionTypeSymbol && types.Capabilities?.AllowsImportedCompositionCalls == true;

    internal Kind Classify(BoundConversionExpression node, TypeSymbol source, TypeSymbol destination)
    {
        var conversion = node.Conversion;
        var target = types.Capabilities;
        if (conversion.IsUserDefined)
        {
            if (conversion.MethodSymbol is { IsStatic: true, Parameters: [{ RefKind: RefKind.None } parameter] } method &&
                CallableSignature.SameStorageType(parameter.Type, source) &&
                CallableSignature.SameStorageType(method.ReturnType, destination) &&
                types.TrySignature(method, out var signature) && members.SupportsTypeArguments(method) &&
                target?.Allows(signature) != false)
                return Kind.UserCall;
            return Kind.Unsupported;
        }

        if (conversion.IsUnboxing && target?.Allows(LinearInstructionKind.ValueUnpack) == true &&
            context.ErasedValueCarrierMetadataName is { } carrierName &&
            ErasedValueConversion.CarrierOwner(carrierName, StandardConversion.Unalias(source), StandardConversion.Unalias(destination)) is { } owner &&
            SymbolEqualityComparer.Default.Equals(owner, context.GetSpecialType(SpecialType.System_Object).ContainingAssembly) &&
            Supports(destination))
            return Kind.ValueUnpack;
        if (conversion.Exists && LinearConstantPattern.IsNullLiteral(node.Expression))
            return Kind.TypedNull;

        if (conversion.Exists && (conversion.IsBoxing || source is TypeParameterSymbol or FunctionReturnTypeSymbol) &&
            target?.Allows(LinearInstructionKind.BoxToObject) == true)
        {
            var underlying = destination.GetNonNullableType();
            if ((conversion.IsBoxing || source is TypeParameterSymbol) &&
                (underlying.TypeKind == TypeKind.Interface ||
                 underlying.SpecialType is SpecialType.System_ValueType or SpecialType.System_Enum && target.Allows(EmissionDeclarationKind.ValueTypeAncestry) ||
                 destination is StructuralUnionTypeSymbol && target.AllowsImportedCompositionCalls) &&
                target.Allows(LinearInstructionKind.ReferenceConvert) && Supports(source) && Supports(destination))
                return Kind.BoxAndConvert;
            if (underlying.SpecialType == SpecialType.System_Object && Supports(source))
                return Kind.Box;
        }
        if (conversion.Exists && (destination is TypeParameterSymbol or FunctionReturnTypeSymbol || conversion.IsUnboxing) &&
            target?.Allows(LinearInstructionKind.UnboxAny) == true && UsesReferenceStorage(source) && Supports(destination))
            return Kind.Unbox;

        if (conversion.IsReference)
        {
            // Intersection views preserve storage. Union payload layouts can differ.
            if (conversion.IsImplicit && target?.AllowsImportedCompositionCalls == true &&
                source is IntersectionTypeSymbol && destination is IntersectionTypeSymbol)
                return Kind.Identity;
            if (target?.Allows(LinearInstructionKind.ReferenceConvert) == true && destination.TypeKind != TypeKind.Delegate &&
                UsesReferenceStorage(source) && UsesReferenceStorage(destination) && Supports(destination) && Supports(source))
                return Kind.Reference;
            if (conversion.IsImplicit && target?.AllowsInterfaceDispatch == true &&
                destination.GetNonNullableType() is NamedTypeSymbol { TypeKind: TypeKind.Interface, Arity: 0 } contract &&
                SourceInterfacePlan.HasSupportedIdentity(contract, target) && Supports(source))
                return Kind.Identity;
        }

        if (conversion.Exists && target?.Allows(EmissionDeclarationKind.Enum) == true)
        {
            if (source.SpecialType == SpecialType.System_Int32 &&
                destination is NamedTypeSymbol { TypeKind: TypeKind.Enum, EnumUnderlyingType.SpecialType: SpecialType.System_Int32 })
                return Kind.EnumFromInt32;
            if (destination.SpecialType == SpecialType.System_Int32 &&
                source is NamedTypeSymbol { TypeKind: TypeKind.Enum, EnumUnderlyingType.SpecialType: SpecialType.System_Int32 })
                return Kind.EnumToInt32;
        }

        if (conversion.IsPointer && source is PointerTypeSymbol && LinearNumeric.IsNumeric(destination.SpecialType) &&
            Supports(source) && Supports(destination))
            return Kind.PointerToInteger;
        if (conversion.IsPointer && destination is PointerTypeSymbol && LinearNumeric.IsNumeric(source.SpecialType) &&
            Supports(source) && Supports(destination))
            return Kind.IntegerToPointer;
        if (!conversion.IsIdentity && conversion.Exists && source is PointerTypeSymbol && destination is PointerTypeSymbol &&
            target?.Allows(LinearInstructionKind.PointerCast) == true && Supports(source) && Supports(destination))
            return Kind.PointerCast;

        if (conversion.IsIdentity || conversion.Exists &&
            source is ArrayTypeSymbol { IsSZArray: true, FixedLength: not null } sized &&
            destination is ArrayTypeSymbol { IsSZArray: true, FixedLength: null } vector &&
            SymbolEqualityComparer.Default.Equals(sized.ElementType, vector.ElementType))
            return Kind.Identity;
        if (conversion.IsNumeric && LinearNumeric.IsNumeric(source.SpecialType) && LinearNumeric.IsNumeric(destination.SpecialType))
            return Kind.Numeric;
        return Kind.Unsupported;
    }
}
