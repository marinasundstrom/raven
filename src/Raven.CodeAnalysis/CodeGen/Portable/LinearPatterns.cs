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

    internal bool Lower<T>(ref T emitter, TypeSymbol input, BoundPattern pattern, int fail, SyntaxNode syntax) where T : LinearPatternEmitter
    {
        if (pattern is BoundDiscardPattern)
        {
            builder.Emit(LinearInstructionKind.Pop, syntax);
            return true;
        }

        var target = types.Capabilities;
        if (pattern is BoundAndPattern conjunction &&
            input.SpecialType is SpecialType.System_Int32 or SpecialType.System_Int64 &&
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
            LinearPatternComparisons.TryInteger(input, comparison, out var integerTest))
        {
            if (!emitter.EmitCandidate(comparison.Value)) return false;
            integerTest.Emit(builder, syntax);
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
        if (pattern is BoundDeconstructPattern { Designator: null or BoundDiscardDesignator } deconstruct)
        {
            if (Receiver.Deconstruction(input, deconstruct.ReceiverType, deconstruct.NarrowedType, syntax, fail) is { } receiverError)
                return emitter.RejectPattern(receiverError, syntax);
            if (Bindings.Deconstruct(deconstruct, members, syntax, out var firstOutput) is { } error)
                return emitter.RejectPattern(error, syntax);
            var parameters = deconstruct.DeconstructMethod.Parameters;
            for (var index = 0; index < deconstruct.Arguments.Length; index++)
            {
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, firstOutput + index);
                if (!Payload(ref emitter, parameters[index].Type, deconstruct.Arguments[index], fail, syntax)) return false;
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
        if (pattern is BoundConstantPattern { Expression: { } candidate, Designator: null or BoundDiscardDesignator })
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
