using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering
{
    private bool PropertyReceiver(BoundExpression? receiver, MethodSymbol accessor, SyntaxNode syntax) =>
        accessor.IsStatic
            ? receiver is null or BoundTypeExpression || Reject("static property receiver must be a type", syntax)
            : Receiver(receiver, accessor.ContainingType!, syntax);

    private bool TemporaryReceiver(BoundExpression receiver, SyntaxNode syntax)
    {
        // Value-returning getters and calls produce copies. Evaluate once before
        // the call arguments and give only that copy an address; never write it back.
        if (!TryType(receiver.Type, false, out var type) || type.IsByReference ||
            capabilities?.Allows(type) != true || !capabilities.Allows(LinearInstructionKind.LocalAddress))
            return Reject("target does not support temporary value receiver storage", syntax);
        if (!LowerValue(receiver)) return false;
        var slot = locals.Reserve(type);
        Add(LinearInstructionKind.StoreLocal, syntax, slot);
        Add(LinearInstructionKind.LocalAddress, syntax, slot);
        return true;
    }

    private bool Receiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax)
    {
        if (owner.IsValueType)
        {
            if (capabilities?.AllowsManagedReferences != true ||
                !(capabilities.Allows(EmissionDeclarationKind.ValueType) && SourceTypePlan.TryCreate(owner, out _, capabilities) || capabilities.AllowsExternalValueInstanceCalls && CallableSignature.IsExternalValue(owner, capabilities.AllowsNestedExternalTypes, capabilities.AllowsInternalExternalSymbols)))
                return Reject("target does not support value receivers", syntax);
            if (!frame.IsStatic && SymbolEqualityComparer.Default.Equals(source.ContainingType, owner) &&
                receiver is null or BoundSelfExpression)
            {
                Add(LinearInstructionKind.Receiver, syntax); return true;
            }
            return receiver switch
            {
                BoundParenthesizedExpression parenthesized => Receiver(parenthesized.Expression, owner, syntax),
                // Captures are immutable value snapshots. Instance receivers get a
                // defensive local copy, never an address into closure storage.
                BoundLocalAccess local when local.Type is NamedTypeSymbol valueType &&
                    (capabilities.AllowsValueCapture(valueType) || TryType(valueType, false, out var captureType) && captureType.Primitive is not null) &&
                    frame.CaptureIndex(local.Local) >= 0 => TemporaryReceiver(local, syntax),
                BoundParameterAccess parameter when parameter.Type is NamedTypeSymbol valueType &&
                    (capabilities.AllowsValueCapture(valueType) || TryType(valueType, false, out var captureType) && captureType.Primitive is not null) &&
                    frame.CaptureIndex(parameter.Parameter) >= 0 => TemporaryReceiver(parameter, syntax),
                BoundLocalAccess local => LowerReference(new BoundAddressOfExpression(local)),
                BoundArrayAccessExpression array => arrays.Read(ref this, array, Syntax(array), address: true),
                BoundParameterAccess parameter => LowerReference(parameter),
                BoundDereferenceExpression dereference => LowerReference(dereference.Reference),
                BoundFieldAccess { Field: { IsReadOnly: true } or { IsConst: true } } field => TemporaryReceiver(field, syntax),
                BoundFieldAccess field => FieldAddress(field.Receiver, field.Field, syntax),
                BoundMemberAccessExpression { Member: FieldSymbol { IsReadOnly: true } or FieldSymbol { IsConst: true } } access => TemporaryReceiver(access, syntax),
                BoundMemberAccessExpression { Member: FieldSymbol field } access => FieldAddress(access.Receiver, field, syntax),
                BoundIndexerAccessExpression or BoundPropertyAccess or BoundInvocationExpression or BoundObjectCreationExpression or BoundConversionExpression or BoundDefaultValueExpression or BoundIndexExpression or BoundRangeExpression => TemporaryReceiver(receiver, syntax),
                BoundMemberAccessExpression { Member: PropertySymbol } => TemporaryReceiver(receiver, syntax),
                _ => Reject("value receiver requires addressable storage or a supported value result", syntax)
            };
        }
        if (receiver is not null)
        {
            if (!LowerValue(receiver)) return false;
            if (receiver.Type is IntersectionTypeSymbol && capabilities?.AllowsImportedCompositionCalls == true)
                instructions.Add(new(LinearInstructionKind.ReferenceConvert, syntax, Type: owner));
            if (receiver.Type.IsValueType && owner.SpecialType == SpecialType.System_Object)
            {
                if (capabilities?.Allows(LinearInstructionKind.BoxToObject) != true) return Reject("target does not support boxed Object receivers", syntax);
                instructions.Add(new(LinearInstructionKind.BoxToObject, syntax, Type: receiver.Type));
            }
            if (receiver.Type.SpecialType == SpecialType.System_String && owner.SpecialType == SpecialType.System_Object &&
                capabilities?.Allows(LinearInstructionKind.ReferenceConvert) == true)
                instructions.Add(new(LinearInstructionKind.ReferenceConvert, syntax, Type: owner));
            // Projected members use the configured nominal backing or one of
            // its interfaces; the bound receiver can still be a vector.
            if (receiver.Type is ArrayTypeSymbol array &&
                capabilities?.Allows(LinearInstructionKind.ReferenceConvert) == true &&
                (owner.TypeKind == TypeKind.Interface &&
                 model.Compilation.ClassifyConversion(receiver.Type, owner, includeUserDefined: false) is { IsImplicit: true, IsReference: true } ||
                 model.Compilation.IsRuntimeArrayShape(owner) && owner.TypeArguments.Length == 1 &&
                 SymbolEqualityComparer.Default.Equals(array.ElementType, owner.TypeArguments[0])))
                instructions.Add(new(LinearInstructionKind.ReferenceConvert, syntax, Type: owner));
            return true;
        }
        var selfCapture = frame.ReceiverIndex(owner);
        if (selfCapture >= 0)
        {
            Add(LinearInstructionKind.LoadCapture, syntax, selfCapture);
            return true;
        }
        if (!frame.IsStatic && owner.IsReferenceType &&
            source.ContainingType is SynthesizedAsyncStateMachineTypeSymbol { ThisField: { } originalReceiver } &&
            SymbolEqualityComparer.Default.Equals(originalReceiver.Type, owner))
        {
            // Implicit reads produced by compound assignment still belong to
            // the original instance, just as explicit self does in MoveNext.
            Add(LinearInstructionKind.Receiver, syntax);
            instructions.Add(new(LinearInstructionKind.LoadField, syntax, Field: originalReceiver));
            return true;
        }
        if (frame.IsStatic || !SymbolEqualityComparer.Default.Equals(source.ContainingType, owner)) return Reject("implicit receiver unavailable", syntax);
        Add(LinearInstructionKind.Receiver, syntax); return true;
    }

    private bool LowerIndexerReceiverAndArguments(BoundIndexerAccessExpression access, MethodSymbol accessor, bool setter)
    {
        var arguments = LinearOperands.Indexed(access.Arguments);
        if (!memberAccess.SupportsPropertyCall(accessor) || capabilities is not null && !capabilities.Allows(EmissionDeclarationKind.IndexerAccessor) ||
            arguments.Count != accessor.Parameters.Length - (setter ? 1 : 0) - (access.Indexer.IsExtensionProperty ? 1 : 0))
            return Reject("unsupported indexed property accessor or arguments", Syntax(access));
        if (access.Indexer.IsExtensionProperty)
        {
            if (!LowerValue(access.Receiver)) return false;
        }
        else if (!PropertyReceiver(access.Receiver, accessor, Syntax(access))) return false;
        for (int i = 0; i < arguments.Count; i++)
            if (!LowerValue(arguments[i])) return false;
        return true;
    }
}
