using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearPatterns(LinearBodyTypes types, LinearBodyMembers members, LinearBodyLocals locals, LinearBodyBuilder builder)
{
    internal LinearPatternReceiver Receiver => new(types, locals, builder);

    internal LinearPatternBindings Bindings => new(types, locals, builder);

    private LinearPatternComparisons Comparisons => new(types, locals, builder);

    private bool Payload<T>(ref T emitter, TypeSymbol input, BoundPattern pattern, int fail, SyntaxNode syntax) where T : LinearPatternEmitter
    {
        // A successfully extracted payload already has its declared type.
        // Like the CLR emitter, bind an exact declaration without an isinst
        // test, which would incorrectly reject a valid nullable payload.
        if (pattern is BoundDeclarationPattern declaration &&
            CallableSignature.SameStorageType(input, declaration.DeclaredType))
            return emitter.BindPattern(declaration.Designator, input, syntax);
        return Lower(ref emitter, input, pattern, fail, syntax);
    }

    private int StorePatternLocal(TypeSymbol type, SyntaxNode syntax)
    {
        if (!types.TryType(type, false, out var storage) || types.Capabilities?.Allows(storage) != true) return -1;
        return LinearOperands.Store(builder, locals, storage, syntax);
    }

    private void LoadSequenceElement(MethodSymbol? indexer, TypeSymbol elementType, SyntaxNode syntax)
    {
        if (indexer is null)
            builder.Add(new(LinearInstructionKind.LoadElement, syntax, Type: elementType));
        else
            builder.Emit(LinearBodyMembers.InstanceCallKind(indexer), syntax, method: indexer);
    }

    private bool CollectionPattern<T>(ref T emitter, TypeSymbol input, BoundPattern pattern, NamedTypeSymbol? contract, int fail, SyntaxNode syntax) where T : LinearPatternEmitter
    {
        var receiver = StorePatternLocal(input, syntax);
        if (receiver < 0 || !Receiver.UsesReferenceStorage(input)) return emitter.RejectPattern("unsupported collection pattern receiver", syntax);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, receiver);
        builder.Emit(LinearInstructionKind.ReferenceIsNull, syntax);
        builder.Emit(LinearInstructionKind.BranchTrue, syntax, fail);
        BoundDesignator? designation;
        if (pattern is BoundDictionaryPattern map && contract is not null)
        {
            var find = contract.GetMembers("Find").OfType<MethodSymbol>().SingleOrDefault(m => m.Parameters.Length == 1);
            var extract = find?.ReturnType.GetMembers("TryGetOutput").OfType<MethodSymbol>()
                .SingleOrDefault(m => m.Parameters is [{ RefKind: RefKind.Out } output] &&
                    CallableSignature.SameStorageType(output.Type, map.ValueType) && m.ReturnType.SpecialType == SpecialType.System_Boolean);
            if (find is null || extract is null || !members.SupportsInstanceCall(find) || !members.SupportsInstanceCall(extract) ||
                !types.TryType(map.ValueType, false, out var valueStorage) || types.Capabilities?.Allows(valueStorage) != true)
                return emitter.RejectPattern("unsupported map lookup contract", syntax);
            foreach (var entry in map.Entries)
            {
                if (!emitter.EmitCandidate(entry.Key)) return false;
                var key = StorePatternLocal(map.KeyType, syntax);
                if (key < 0) return emitter.RejectPattern("unsupported map key storage", syntax);
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, receiver);
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, key);
                builder.Emit(LinearBodyMembers.InstanceCallKind(find), syntax, method: find);
                var optional = StorePatternLocal(find.ReturnType, syntax);
                if (optional < 0) return emitter.RejectPattern("unsupported optional storage", syntax);
                var value = locals.Reserve(valueStorage);
                builder.Emit(LinearInstructionKind.LocalAddress, syntax, optional);
                builder.Emit(LinearInstructionKind.LocalAddress, syntax, value);
                builder.Emit(LinearBodyMembers.InstanceCallKind(extract), syntax, method: extract);
                builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, value);
                if (!Payload(ref emitter, map.ValueType, entry.Pattern, fail, syntax)) return false;
            }
            designation = map.Designator;
        }
        else
        {
            var sequence = (BoundPositionalPattern)pattern;
            MethodSymbol? item = null;
            TypeSymbol elementType;
            var intType = emitter.PatternType(SpecialType.System_Int32);
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, receiver);
            if (input.GetNonNullableType() is ArrayTypeSymbol { IsSZArray: true } vector)
            {
                elementType = vector.ElementType;
                builder.Emit(LinearInstructionKind.ArrayLength, syntax);
            }
            else if (contract is not null)
            {
                var count = SequenceCollectionMembers.GetProperties(contract, "Count")
                    .FirstOrDefault(p => p.Parameters.IsEmpty)?.GetMethod;
                item = SequenceCollectionMembers.GetProperties(contract, "Item")
                    .FirstOrDefault(p => p.Parameters.Length == 1)?.GetMethod;
                if (count is null || item is null || !members.SupportsInstanceCall(count) || !members.SupportsInstanceCall(item))
                    return emitter.RejectPattern("unsupported sequence pattern contract", syntax);
                elementType = item.ReturnType;
                builder.Emit(LinearBodyMembers.InstanceCallKind(count), syntax, method: count);
            }
            else
                return emitter.RejectPattern("unsupported sequence pattern receiver", syntax);
            if (!types.TryType(intType, false, out var intStorage) || types.Capabilities?.Allows(intStorage) != true)
                return emitter.RejectPattern("unsupported sequence length", syntax);
            var length = LinearOperands.Store(builder, locals, intStorage, syntax);
            long minimumLength = sequence.ElementWidths.Sum(width => (long)Math.Max(0, width));
            if (minimumLength > int.MaxValue)
            {
                builder.Emit(LinearInstructionKind.Branch, syntax, fail);
                return true;
            }
            var required = (int)minimumLength;
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, length);
            builder.Emit(LinearInstructionKind.Constant, syntax, required);
            builder.Emit(sequence.RestIndex < 0 ? LinearInstructionKind.Equal : LinearInstructionKind.Less, syntax);
            builder.Emit(sequence.RestIndex < 0 ? LinearInstructionKind.BranchFalse : LinearInstructionKind.BranchTrue, syntax, fail);
            static void LoadOffset(LinearBodyBuilder builder, SyntaxNode syntax, BoundPositionalPattern sequence, int length, int required, int index, int fixedOffset)
            {
                if (sequence.RestIndex >= 0 && index > sequence.RestIndex)
                {
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, length);
                    builder.Emit(LinearInstructionKind.Constant, syntax, required - fixedOffset);
                    builder.Emit(LinearInstructionKind.Subtract, syntax);
                }
                else
                    builder.Emit(LinearInstructionKind.Constant, syntax, fixedOffset);
            }

            var offset = 0;
            for (var i = 0; i < sequence.Elements.Length; i++)
            {
                var element = sequence.Elements[i];
                if (element is not BoundDiscardPattern && sequence.ElementKinds[i] == BoundPositionalPattern.SequenceElementKind.Single)
                {
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, receiver);
                    LoadOffset(builder, syntax, sequence, length, required, i, offset);
                    LoadSequenceElement(item, elementType, syntax);
                    if (!Payload(ref emitter, elementType, element, fail, syntax)) return false;
                }
                else if (element is not BoundDiscardPattern)
                {
                    var sliceType = types.PatternArray(elementType);
                    if (types.Capabilities?.AllowsArrays != true || !types.TryType(sliceType, false, out var storage) || !types.Capabilities.Allows(storage))
                        return emitter.RejectPattern("unsupported sequence capture array type", syntax);

                    if (i == sequence.RestIndex)
                    {
                        builder.Emit(LinearInstructionKind.LoadLocal, syntax, length);
                        builder.Emit(LinearInstructionKind.Constant, syntax, required);
                        builder.Emit(LinearInstructionKind.Subtract, syntax);
                    }
                    else
                        builder.Emit(LinearInstructionKind.Constant, syntax, sequence.ElementWidths[i]);

                    var size = LinearOperands.Store(builder, locals, intStorage, syntax);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, size);
                    builder.Add(new(LinearInstructionKind.NewArray, syntax, Type: elementType));
                    var slice = LinearOperands.Store(builder, locals, storage, syntax);
                    LoadOffset(builder, syntax, sequence, length, required, i, offset);
                    var start = LinearOperands.Store(builder, locals, intStorage, syntax);
                    builder.Emit(LinearInstructionKind.Constant, syntax, 0);
                    var position = LinearOperands.Store(builder, locals, intStorage, syntax);
                    var copy = builder.DefineLabel();
                    var done = builder.DefineLabel();
                    builder.Emit(LinearInstructionKind.Label, syntax, copy);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, position);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, size);
                    builder.Emit(LinearInstructionKind.Less, syntax);
                    builder.Emit(LinearInstructionKind.BranchFalse, syntax, done);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, slice);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, position);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, receiver);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, start);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, position);
                    builder.Emit(LinearInstructionKind.Add, syntax);
                    LoadSequenceElement(item, elementType, syntax);
                    builder.Add(new(LinearInstructionKind.StoreElement, syntax, Type: elementType));
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, position);
                    builder.Emit(LinearInstructionKind.Constant, syntax, 1);
                    builder.Emit(LinearInstructionKind.Add, syntax);
                    builder.Emit(LinearInstructionKind.StoreLocal, syntax, position);
                    builder.Emit(LinearInstructionKind.Branch, syntax, copy);
                    builder.Emit(LinearInstructionKind.Label, syntax, done);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, slice);
                    if (!Payload(ref emitter, sliceType, element, fail, syntax)) return false;
                }
                offset += Math.Max(0, sequence.ElementWidths[i]);
            }
            designation = sequence.Designator;
        }
        if (designation is null) return true;
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, receiver);
        return emitter.BindPattern(designation, input, syntax);
    }

    internal bool Lower<T>(ref T emitter, TypeSymbol input, BoundPattern pattern, int fail, SyntaxNode syntax) where T : LinearPatternEmitter
    {
        if (pattern is BoundDiscardPattern)
        {
            builder.Emit(LinearInstructionKind.Pop, syntax);
            return true;
        }

        if (pattern is BoundGuardedPattern guarded)
        {
            if (guarded.GuardPattern is { } test)
            {
                var subject = StorePatternLocal(input, syntax);
                if (subject < 0)
                    return emitter.RejectPattern("unsupported guarded pattern input", syntax);
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, subject);
                if (!Lower(ref emitter, input, guarded.Pattern, fail, syntax))
                    return false;
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, subject);
                return Lower(ref emitter, input, test, fail, syntax);
            }

            if (!Lower(ref emitter, input, guarded.Pattern, fail, syntax))
                return false;
            if (guarded.GuardExpression is { } condition)
            {
                if (!emitter.EmitCandidate(condition))
                    return false;
                builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
            }
            return true;
        }

        var target = types.Capabilities;
        if (pattern is BoundPositionalPattern { IsSequence: false, RestIndex: < 0 } positional &&
            input is TupleTypeSymbol tuple && target?.Allows(LinearInstructionKind.LoadTupleElement) == true)
        {
            var fields = tuple.TupleElements;
            if (fields.Length != positional.Elements.Length)
                return emitter.RejectPattern("unexpected tuple pattern arity", syntax);
            var source = StorePatternLocal(input, syntax);
            if (source < 0)
                return emitter.RejectPattern("unsupported tuple pattern receiver", syntax);

            for (var i = 0; i < fields.Length; i++)
            {
                var element = positional.Elements[i];
                if (element is BoundDiscardPattern)
                    continue;

                builder.Emit(LinearInstructionKind.LoadLocal, syntax, source);
                builder.Add(new(LinearInstructionKind.LoadTupleElement, syntax, i, Type: tuple));
                if (!Payload(ref emitter, fields[i].Type, element, fail, syntax))
                    return false;
            }

            if (positional.Designator is not { } whole)
                return true;
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, source);
            return emitter.BindPattern(whole, input, syntax);
        }

        if (pattern is BoundAndPattern { Left: BoundDeclarationPattern narrowing, Right: var shape } &&
            shape is BoundDictionaryPattern or BoundPositionalPattern { IsSequence: true } &&
            Receiver.UsesReferenceStorage(input) && narrowing.DeclaredType.IsReferenceType)
        {
            var original = StorePatternLocal(input, syntax);
            if (original < 0) return emitter.RejectPattern("unsupported narrowed pattern receiver", syntax);
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, original);
            if (!Lower(ref emitter, input, narrowing, fail, syntax)) return false;
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, original);
            builder.Add(new(LinearInstructionKind.ReferenceConvert, syntax, Type: narrowing.DeclaredType));
            return Lower(ref emitter, narrowing.DeclaredType, shape, fail, syntax);
        }
        if (pattern is BoundPositionalPattern { IsSequence: true } &&
            input.GetNonNullableType() is ArrayTypeSymbol { IsSZArray: true } && types.Capabilities?.AllowsArrays == true)
            return CollectionPattern(ref emitter, input, pattern, null, fail, syntax);
        if (input.GetNonNullableType() is NamedTypeSymbol collectionType &&
            pattern is BoundDictionaryPattern or BoundPositionalPattern { IsSequence: true } &&
            emitter.PatternCollection(collectionType, pattern is BoundDictionaryPattern) is { } contract)
            return CollectionPattern(ref emitter, input, pattern, contract, fail, syntax);
        if (pattern is BoundOrPattern alternatives && !alternatives.GetDesignators().Any())
        {
            var subject = StorePatternLocal(input, syntax);
            if (subject < 0) return emitter.RejectPattern("unsupported alternative pattern input", syntax);
            var tryRight = builder.DefineLabel();
            var matched = builder.DefineLabel();
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, subject);
            if (!Lower(ref emitter, input, alternatives.Left, tryRight, syntax)) return false;
            builder.Emit(LinearInstructionKind.Branch, syntax, matched);
            builder.Emit(LinearInstructionKind.Label, syntax, tryRight);
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, subject);
            if (!Lower(ref emitter, input, alternatives.Right, fail, syntax)) return false;
            builder.Emit(LinearInstructionKind.Label, syntax, matched);
            return true;
        }
        if (pattern is BoundAndPattern conjunction &&
            LinearNumeric.IsNumeric(input.SpecialType) &&
            !conjunction.GetDesignators().Any() && types.TryType(input, false, out var conjunctionType) &&
            target?.Allows(conjunctionType) == true)
        {
            // Each predicate consumes its input. Spill once so the right
            // predicate sees the same value, only after the left succeeds.
            var subject = LinearOperands.Store(builder, locals, conjunctionType, syntax);
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, subject);
            if (!Lower(ref emitter, input, conjunction.Left, fail, syntax)) return false;
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, subject);
            return Lower(ref emitter, input, conjunction.Right, fail, syntax);
        }
        if (pattern is BoundComparisonPattern comparison &&
            LinearPatternComparisons.TryNumeric(input, comparison, out var numericTest))
        {
            if (!emitter.EmitCandidate(comparison.Value)) return false;
            numericTest.Emit(builder, syntax);
            builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
            return true;
        }
        if (pattern is BoundComparisonPattern { Operator: BoundComparisonPatternOperator.Equals or BoundComparisonPatternOperator.NotEquals } equality &&
            types.TryType(input, false, out var equalityInput) && target?.Allows(equalityInput) == true)
        {
            var objectType = emitter.PatternType(SpecialType.System_Object);
            if (equality.Value.Type is not { } valueType ||
                Comparisons.BeginObject(objectType, members, input, syntax, out var storage, out var left) is not { } objectEquals)
                return emitter.RejectPattern("runtime value pattern requires Object equality", syntax);
            if (!emitter.EmitCandidate(equality.Value)) return false;
            Comparisons.FinishObject(objectEquals, storage, left, valueType,
                equality.Operator == BoundComparisonPatternOperator.NotEquals, syntax, fail);
            return true;
        }
        if (pattern is BoundNotPattern negated && !negated.GetDesignators().Any())
        {
            var accepted = builder.DefineLabel();
            if (!Lower(ref emitter, input, negated.Pattern, accepted, syntax)) return false;
            builder.Emit(LinearInstructionKind.Branch, syntax, fail);
            builder.Emit(LinearInstructionKind.Label, syntax, accepted);
            return true;
        }
        if (pattern is BoundDeclarationPattern { Designator: BoundSingleVariableDesignator } capture &&
            Receiver.TryCapture(input, capture.DeclaredType, syntax, fail))
            return emitter.BindPattern(capture.Designator, capture.DeclaredType, syntax);
        if (pattern is BoundConstantPattern constant && Receiver.UsesReferenceStorage(input) &&
            LinearConstantPattern.IsNull(constant) &&
            constant.Designator is null or BoundDiscardDesignator && target?.Allows(LinearInstructionKind.ReferenceIsNull) == true)
        {
            builder.Emit(LinearInstructionKind.ReferenceIsNull, syntax);
            builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
            return true;
        }
        if (pattern is BoundConstantPattern character && input.SpecialType == SpecialType.System_Char &&
            character.Designator is null or BoundDiscardDesignator &&
            emitter.UseGraphemeChar &&
            LinearGrapheme.Text(character.LiteralType?.ConstantValue ?? (character.Expression as BoundLiteralExpression)?.Value) is { } graphemeText)
        {
            if (input is not NamedTypeSymbol owner ||
                !LinearGrapheme.TryComparison(types, members, owner, out var graphemeTest))
                return emitter.RejectPattern("grapheme equality contract unavailable", syntax);
            graphemeTest.EmitReceiver(builder, locals, syntax);
            if (!LinearGrapheme.TryEmitLiteral(types, builder, emitter.PatternType(SpecialType.System_Char), graphemeText, syntax))
                return emitter.RejectPattern("grapheme construction contract unavailable", syntax);
            builder.Emit(LinearInstructionKind.ValueInstanceCall, syntax, method: graphemeTest.Method);
            builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
            return true;
        }
        if (pattern is BoundDeclarationPattern { Designator: BoundDiscardDesignator } tested &&
            Receiver.CanTest(input, tested.DeclaredType))
        {
            builder.Add(new(LinearInstructionKind.TypeTest, syntax, Type: tested.DeclaredType));
            builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
            return true;
        }
        if (pattern is BoundDeconstructPattern deconstruct)
        {
            var whole = deconstruct.Designator as BoundSingleVariableDesignator;
            var type = whole?.Local.Type ?? deconstruct.ReceiverType;
            if (Receiver.Deconstruction(input, type, deconstruct.NarrowedType, syntax, fail) is { } receiverError)
                return emitter.RejectPattern(receiverError, syntax);
            var original = -1;
            if (whole is not null)
            {
                original = StorePatternLocal(type, syntax);
                if (original < 0)
                    return emitter.RejectPattern("unsupported deconstruction capture", syntax);
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, original);
            }
            if (Bindings.Deconstruct(deconstruct, members, syntax, out var firstOutput) is { } error)
                return emitter.RejectPattern(error, syntax);
            var parameters = deconstruct.DeconstructMethod.Parameters;
            for (var index = 0; index < deconstruct.Arguments.Length; index++)
            {
                if (deconstruct.Arguments[index] is BoundDiscardPattern) continue;
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, firstOutput + index);
                if (!Payload(ref emitter, parameters[index].Type, deconstruct.Arguments[index], fail, syntax)) return false;
            }
            if (whole is not null)
            {
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, original);
                return emitter.BindPattern(whole, type, syntax);
            }
            return true;
        }
        if (pattern is BoundDeclarationPattern declaration && CallableSignature.SameStorageType(input, declaration.DeclaredType))
            return emitter.BindPattern(declaration.Designator, input, syntax);
        if (pattern is BoundPropertyPattern propertyPattern &&
            Receiver.TryProperty(input, propertyPattern.ReceiverType, syntax, fail, out var receiverSlot))
        {
            var receiverType = propertyPattern.ReceiverType;
            foreach (var item in propertyPattern.Properties)
            {
                if (receiverType is ArrayTypeSymbol &&
                    item.Member is PropertySymbol { ContainingType.SpecialType: SpecialType.System_Array, Name: "Length" })
                {
                    if (target?.Allows(LinearInstructionKind.ArrayLength) != true)
                        return emitter.RejectPattern("target does not support array length patterns", syntax);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, receiverSlot);
                    builder.Emit(LinearInstructionKind.ArrayLength, syntax);
                }
                else
                {
                    if (item.Member is not PropertySymbol { GetMethod: { IsStatic: false } accessor } || !members.SupportsInstanceCall(accessor))
                        return emitter.RejectPattern("unsupported property pattern member", syntax);
                    var load = receiverType.IsValueType ? LinearInstructionKind.LocalAddress : LinearInstructionKind.LoadLocal;
                    builder.Add(new(load, syntax, receiverSlot, Type: receiverType));
                    builder.Emit(LinearBodyMembers.InstanceCallKind(accessor), syntax, method: accessor);
                }
                if (!Payload(ref emitter, item.Type, item.Pattern, fail, syntax)) return false;
            }
            if (propertyPattern.Designator is { } designator)
            {
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, receiverSlot);
                return emitter.BindPattern(designator, receiverType, syntax);
            }
            return true;
        }
        if (pattern is BoundConstantPattern { Expression: { } candidate, Designator: null or BoundDiscardDesignator } scalarPattern)
        {
            if (LinearConstantPattern.IsText(input, candidate))
            {
                var textOwner = emitter.PatternType(SpecialType.System_String);
                if (Comparisons.BeginText(textOwner, syntax, fail) is not { } equals)
                    return emitter.RejectPattern("string constant pattern requires text equality", syntax);
                if (!emitter.EmitCandidate(candidate)) return false;
                builder.Emit(LinearInstructionKind.Call, syntax, method: equals);
                builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
                return true;
            }
            if (LinearConstantPattern.TryScalar(input, candidate, out var scalar))
            {
                if (input.SpecialType is SpecialType.System_Single or SpecialType.System_Double &&
                    LinearConstantPattern.IsNaN(scalarPattern.ConstantValue))
                {
                    // NaN is the only floating-point value unequal to itself.
                    var slot = StorePatternLocal(input, syntax);
                    if (slot < 0) return emitter.RejectPattern("unsupported NaN subject", syntax);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, slot);
                    builder.Emit(LinearInstructionKind.LoadLocal, syntax, slot);
                    builder.Emit(LinearInstructionKind.Equal, syntax);
                    builder.Emit(LinearInstructionKind.BranchTrue, syntax, fail);
                    return true;
                }
                scalar.NormalizeEnum(builder, syntax);
                if (!emitter.EmitCandidate(candidate)) return false;
                scalar.Finish(builder, syntax, fail);
                return true;
            }
        }
        return Extract(ref emitter, input, pattern, fail, syntax);
    }

    private bool Extract<T>(ref T emitter, TypeSymbol input, BoundPattern pattern, int fail, SyntaxNode syntax) where T : LinearPatternEmitter
    {
        if (!LinearUnionPattern.TryExtract(input, pattern, types, members, locals, builder, syntax, fail, out var payload))
            return emitter.RejectPattern("unsupported pattern " + pattern.GetType().Name + " from " + input.ToDisplayString() + " to " + pattern.Type.ToDisplayString(), syntax);
        if (pattern is BoundUnionMemberPattern member)
        {
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, payload.Slot);
            return Payload(ref emitter, payload.PayloadType, member.Pattern, fail, syntax);
        }
        if (pattern is BoundDeclarationPattern extracted)
        {
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, payload.Slot);
            return emitter.BindPattern(extracted.Designator, payload.PayloadType, syntax);
        }
        var casePattern = (BoundCasePattern)pattern;
        var parameters = casePattern.CaseSymbol.ConstructorParameters;
        if (casePattern.Arguments.Length != parameters.Length)
            return emitter.RejectPattern("case payload arity mismatch", syntax);
        for (var i = 0; i < parameters.Length; i++)
        {
            if (casePattern.Arguments[i] is BoundDiscardPattern)
                continue;
            if (payload.LoadProperty(casePattern.CaseSymbol, parameters[i].Name, members, builder, syntax) is not { } propertyType)
                return emitter.RejectPattern("unsupported case payload accessor", syntax);
            if (!Payload(ref emitter, propertyType, casePattern.Arguments[i], fail, syntax)) return false;
        }
        if (casePattern.Designator is not null)
        {
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, payload.Slot);
            return emitter.BindPattern(casePattern.Designator, payload.PayloadType, syntax);
        }
        return true;
    }
}
