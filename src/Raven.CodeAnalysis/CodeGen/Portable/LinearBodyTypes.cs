using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearBodyTypes(LoweringContext context, EmissionCapabilities? capabilities)
{
    internal EmissionCapabilities? Capabilities => capabilities;

    internal TypeSymbol PatternArray(TypeSymbol element) => context.CreateArrayTypeSymbol(element, 1, null);

    internal static bool HasGenericValueReturn(MethodSymbol method)
        => method.ContainingType is not { TypeKind: TypeKind.Delegate, Name: not "Func" } &&
            (method.OriginalDefinition ?? method).ReturnType is TypeParameterSymbol;

    internal bool ReturnsValue(MethodSymbol method)
    {
        if (capabilities is { AllowsFunctionReturnProjection: true } projection)
        {
            if (method.DeclaredFunctionType is StructuralFunctionTypeSymbol dependent)
                return CallableSignature.TryFunction(dependent, out var shape, projection) && shape.ReturnsValue;
            if (method.OriginalDefinition is { DeclaredFunctionType: null, ReturnType: FunctionReturnTypeSymbol })
                return true;
        }

        if (method.ContainingType is { TypeKind: TypeKind.Delegate } callable && capabilities is not null &&
            CallableSignature.TryFunction(callable, out var callableShape, capabilities))
            return callableShape.ReturnsValue;

        return HasGenericValueReturn(method) || UnitReturn.IsGetter(method) ||
            TryType(method.ReturnType, true, out var result) && result.Primitive != EmissionPrimitiveType.NoResult ||
            capabilities?.AllowsImportedCompositionCalls == true && method.ReturnType is (IntersectionTypeSymbol or StructuralUnionTypeSymbol) &&
                TrySignature(method, out var signature) && signature.ReturnsValue;
    }

    internal bool TryType(TypeSymbol type, bool result, out EmissionType value)
    {
        if (type is AddressTypeSymbol address)
        {
            value = default;
            if (result || capabilities?.AllowsManagedReferences != true ||
                !TryType(address.ReferencedType, false, out var element) || element.IsByReference)
                return false;
            value = element with { IsByReference = true };
            return true;
        }

        // Fixed lengths constrain source values, not vector storage inside a body.
        var storage = type is ArrayTypeSymbol { Rank: 1, FixedLength: not null } array
            ? context.CreateArrayTypeSymbol(array.ElementType, 1, null)
            : type;
        return CallableSignature.TryType(storage, result, out value, capabilities);
    }

    internal bool TrySignature(MethodSymbol method, [NotNullWhen(true)] out CallableSignature? signature)
        => CallableSignature.TryCreate(method, out signature, capabilities);
}
