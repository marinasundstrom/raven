using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearReceivers(MethodSymbol source, LinearBodyFrame frame,
    LinearBodyTypes types, LinearBodyMembers members, LinearBodyLocals locals, LinearBodyBuilder builder)
{
    internal bool Property<T>(ref T emitter, BoundExpression? receiver, MethodSymbol accessor, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        if (accessor.IsStatic)
            return receiver is null or BoundTypeExpression || emitter.RejectReceiver("static property receiver must be a type", syntax);
        if (accessor.ContainingType is not { } owner)
            return emitter.RejectReceiver("instance property requires a containing type", syntax);
        return Lower(ref emitter, receiver, owner, syntax);
    }

    internal bool Temporary<T>(ref T emitter, BoundExpression receiver, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        // Evaluate a value result once before the arguments. Never write the copy back.
        var target = types.Capabilities;
        if (receiver.Type is not { } input || !types.TryType(input, false, out var storage) || storage.IsByReference ||
            target?.Allows(storage) != true || !target.Allows(LinearInstructionKind.LocalAddress))
            return emitter.RejectReceiver("target does not support temporary value receiver storage", syntax);
        if (!emitter.ReceiverValue(receiver)) return false;
        var slot = locals.Reserve(storage);
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, slot);
        builder.Emit(LinearInstructionKind.LocalAddress, syntax, slot);
        return true;
    }

    private bool IsSnapshot(Symbol symbol, TypeSymbol? input, EmissionCapabilities target)
    {
        // Captures are immutable snapshots. Only a defensive copy can be addressed.
        return input is NamedTypeSymbol valueType && frame.CaptureIndex(symbol) >= 0 &&
            (target.AllowsValueCapture(valueType) || types.TryType(valueType, false, out var storage) && storage.Primitive is not null);
    }

    private bool Value<T>(ref T emitter, BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        if (types.Capabilities is not { AllowsManagedReferences: true } target ||
            !(target.Allows(EmissionDeclarationKind.ValueType) && SourceTypePlan.TryCreate(owner, out _, target) ||
              target.AllowsExternalValueInstanceCalls && CallableSignature.IsExternalValue(owner, target.AllowsNestedExternalTypes, target.AllowsInternalExternalSymbols)))
            return emitter.RejectReceiver("target does not support value receivers", syntax);
        return Address(ref emitter, receiver, owner, target, syntax);
    }

    internal bool Constrained<T>(ref T emitter, BoundExpression receiver, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        if (types.Capabilities is not { AllowsManagedReferences: true } target)
            return emitter.RejectReceiver("target does not support constrained receiver addresses", syntax);

        return Address(ref emitter, receiver, null, target, syntax);
    }

    private bool Address<T>(ref T emitter, BoundExpression? receiver, NamedTypeSymbol? owner,
        EmissionCapabilities target, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        while (receiver is BoundParenthesizedExpression grouped)
            receiver = grouped.Expression;
        if (owner is not null && receiver is null or BoundSelfExpression && !frame.IsStatic &&
            SymbolEqualityComparer.Default.Equals(source.ContainingType, owner))
        {
            builder.Emit(LinearInstructionKind.Receiver, syntax);
            return true;
        }
        return receiver switch
        {
            BoundLocalAccess local when IsSnapshot(local.Local, local.Type, target) => Temporary(ref emitter, local, syntax),
            BoundParameterAccess parameter when IsSnapshot(parameter.Parameter, parameter.Type, target) => Temporary(ref emitter, parameter, syntax),
            BoundLocalAccess local => emitter.ReceiverReference(new BoundAddressOfExpression(local)),
            BoundArrayAccessExpression array => emitter.ReceiverArrayAddress(array),
            BoundParameterAccess parameter => emitter.ReceiverReference(parameter),
            BoundDereferenceExpression dereference => emitter.ReceiverReference(dereference.Reference),
            BoundFieldAccess access when access.Field.IsReadOnly || access.Field.IsConst => Temporary(ref emitter, access, syntax),
            BoundFieldAccess access => emitter.ReceiverFieldAddress(access.Receiver, access.Field, syntax),
            BoundMemberAccessExpression { Member: FieldSymbol member } access when member.IsReadOnly || member.IsConst => Temporary(ref emitter, access, syntax),
            BoundMemberAccessExpression { Member: FieldSymbol member } access => emitter.ReceiverFieldAddress(access.Receiver, member, syntax),
            BoundMemberAccessExpression { Member: PropertySymbol } access => Temporary(ref emitter, access, syntax),
            BoundIndexerAccessExpression or BoundPropertyAccess or BoundInvocationExpression or BoundObjectCreationExpression or
                BoundConversionExpression or BoundDefaultValueExpression or BoundIndexExpression or BoundRangeExpression =>
                Temporary(ref emitter, receiver, syntax),
            _ => emitter.RejectReceiver("value receiver requires addressable storage or a supported value result", syntax)
        };
    }

    internal bool Lower<T>(ref T emitter, BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        if (owner.IsValueType)
            return Value(ref emitter, receiver, owner, syntax);
        if (receiver is not null)
        {
            if (receiver.Type is not { } input)
                return emitter.RejectReceiver("receiver requires a type", syntax);
            if (!emitter.ReceiverValue(receiver)) return false;
            var target = types.Capabilities;
            if (input is IntersectionTypeSymbol && target?.AllowsImportedCompositionCalls == true)
                builder.Add(new(LinearInstructionKind.ReferenceConvert, syntax, Type: owner));
            if (input.IsValueType && owner.SpecialType == SpecialType.System_Object)
            {
                if (target?.Allows(LinearInstructionKind.BoxToObject) != true)
                    return emitter.RejectReceiver("target does not support boxed Object receivers", syntax);
                builder.Add(new(LinearInstructionKind.BoxToObject, syntax, Type: input));
            }
            if (input.SpecialType == SpecialType.System_String && owner.SpecialType == SpecialType.System_Object &&
                target?.Allows(LinearInstructionKind.ReferenceConvert) == true)
                builder.Add(new(LinearInstructionKind.ReferenceConvert, syntax, Type: owner));
            if (input is ArrayTypeSymbol array && target?.Allows(LinearInstructionKind.ReferenceConvert) == true &&
                emitter.ProjectsArray(array, owner))
                builder.Add(new(LinearInstructionKind.ReferenceConvert, syntax, Type: owner));
            return true;
        }
        var capture = frame.ReceiverIndex(owner);
        if (capture >= 0)
        {
            builder.Emit(LinearInstructionKind.LoadCapture, syntax, capture);
            return true;
        }
        if (!frame.IsStatic && owner.IsReferenceType &&
            source.ContainingType is SynthesizedAsyncStateMachineTypeSymbol { ThisField: { } original } &&
            SymbolEqualityComparer.Default.Equals(original.Type, owner))
        {
            // Implicit reads in MoveNext belong to the original instance.
            builder.Emit(LinearInstructionKind.Receiver, syntax);
            builder.Add(new(LinearInstructionKind.LoadField, syntax, Field: original));
            return true;
        }
        if (frame.IsStatic || !SymbolEqualityComparer.Default.Equals(source.ContainingType, owner))
            return emitter.RejectReceiver("implicit receiver unavailable", syntax);
        builder.Emit(LinearInstructionKind.Receiver, syntax);
        return true;
    }

    internal bool Indexer<T>(ref T emitter, BoundIndexerAccessExpression access, MethodSymbol accessor, bool setter, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        var arguments = LinearOperands.Indexed(access.Arguments);
        var count = arguments.Count;
        var extension = access.Indexer.IsExtensionProperty;
        if (!members.SupportsPropertyCall(accessor) || types.Capabilities?.Allows(EmissionDeclarationKind.IndexerAccessor) == false ||
            count != accessor.Parameters.Length - (setter ? 1 : 0) - (extension ? 1 : 0))
            return emitter.RejectReceiver("unsupported indexed property accessor or arguments", syntax);
        if (extension)
        {
            if (!emitter.ReceiverValue(access.Receiver)) return false;
        }
        else if (!Property(ref emitter, access.Receiver, accessor, syntax)) return false;
        for (var i = 0; i < count; i++)
            if (!emitter.ReceiverValue(arguments[i])) return false;
        return true;
    }

    internal bool ReadField<T>(ref T emitter, BoundExpression expression, FieldSymbol member,
        BoundExpression? receiver, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        if (LinearConstants.TryField(member, types.Capabilities, builder, syntax))
        {
            return true;
        }
        if (!members.SupportsField(member))
        {
            return emitter.RejectReceiver("lowered expression " + expression.GetType().Name, syntax);
        }
        if (!member.IsStatic)
        {
            if (member.ContainingType is not { } owner)
            {
                return emitter.RejectReceiver("instance field requires a containing type", syntax);
            }
            if (!Lower(ref emitter, receiver, owner, syntax))
            {
                return false;
            }
        }
        builder.Add(new LinearInstruction(LinearInstructionKind.LoadField, syntax, Field: member));
        return true;
    }

    private void EmitGetter(MethodSymbol getter, BoundExpression? receiver, SyntaxNode syntax)
    {
        var kind = getter.IsStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(getter, receiver);
        builder.Emit(kind, syntax, method: getter);
    }

    internal bool ReadIndexer<T>(ref T emitter, BoundIndexerAccessExpression access,
        SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        if (access.Indexer.GetMethod is not { } getter)
        {
            return emitter.RejectReceiver("lowered expression " + access.GetType().Name, syntax);
        }
        if (!Indexer(ref emitter, access, getter, false, syntax))
        {
            return false;
        }
        EmitGetter(getter, access.Receiver, syntax);
        return true;
    }

    internal bool ReadProperty<T>(ref T emitter, BoundExpression expression, PropertySymbol property,
        BoundExpression? receiver, Compilation compilation, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        if (property is StructuralFunctionPropertySymbol inspection)
        {
            return ReadFunction(ref emitter, inspection, receiver, syntax);
        }
        if (property.GetMethod is not { } getter)
        {
            return emitter.RejectReceiver("lowered expression " + expression.GetType().Name, syntax);
        }
        if (property.Name == "Length" && !property.IsStatic && receiver is { Type: { } input } array &&
            property.Type.SpecialType == SpecialType.System_Int32 && getter.Parameters.Length == 0 &&
            LinearArrays.TryStorage(types, input, out _) && property.ContainingType is { } owner &&
            (owner.SpecialType == SpecialType.System_Array || compilation.IsRuntimeArrayShape(owner)))
        {
            if (!emitter.ReceiverValue(array))
            {
                return false;
            }
            builder.Emit(LinearInstructionKind.ArrayLength, syntax);
            return true;
        }
        if (!members.SupportsPropertyCall(getter))
        {
            return emitter.RejectReceiver("lowered expression " + expression.GetType().Name, syntax);
        }
        if (types.Capabilities?.Allows(LinearInstructionKind.ConstrainedCall) == true &&
            getter is { IsAbstract: true, ContainingType.TypeKind: TypeKind.Interface } &&
            receiver?.Type is TypeParameterSymbol parameter)
        {
            if (!getter.IsStatic && !Constrained(ref emitter, receiver, syntax))
                return false;
            var contract = getter is NativeSelfMethodSymbol projected ? projected.AdapterMethod : getter;
            builder.Add(new(LinearInstructionKind.ConstrainedCall, syntax, Method: contract, Type: parameter));
            return true;
        }
        if (!Property(ref emitter, receiver, getter, syntax))
        {
            return false;
        }
        EmitGetter(getter, receiver, syntax);
        return true;
    }

    private bool ReadFunction<T>(ref T emitter, StructuralFunctionPropertySymbol property,
        BoundExpression? receiver, SyntaxNode syntax) where T : LinearReceiverEmitter
    {
        if (receiver is not { } subject)
        {
            return emitter.RejectReceiver("structural function inspection requires a receiver", syntax);
        }
        var binding = property.Binding;
        var target = types.Capabilities;
        if (!types.TrySignature(binding.CurrentGetter, out var currentSignature) ||
            !types.TrySignature(binding.Resolver, out var resolverSignature) ||
            target is { } available && (!available.Allows(currentSignature) || !available.Allows(resolverSignature)))
        {
            return emitter.RejectReceiver("unsupported structural function inspection contract", syntax);
        }
        builder.Emit(LinearInstructionKind.Call, syntax, method: binding.CurrentGetter);
        if (!emitter.ReceiverValue(subject))
        {
            return false;
        }
        var input = subject.Type;
        var conversion = input is TypeParameterSymbol ? LinearInstructionKind.BoxToObject : LinearInstructionKind.ReferenceConvert;
        if (target?.Allows(conversion) != true)
        {
            return emitter.RejectReceiver("unsupported structural function receiver conversion", syntax);
        }
        var destination = input is TypeParameterSymbol ? input : binding.Resolver.Parameters[0].Type;
        builder.Add(new LinearInstruction(conversion, syntax, Type: destination));
        builder.Emit(LinearBodyMembers.InstanceCallKind(binding.Resolver), syntax, method: binding.Resolver);
        return true;
    }
}
