using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearArrayLowering(LinearBodyTypes types, LinearBodyMembers members,
    LinearBodyLocals locals, LinearBodyBuilder builder, IntrinsicTypeServices services)
{
    internal bool Supports(TypeSymbol? type) =>
        type is not null && LinearArrays.TryStorage(types, type, out _);

    private bool ReceiverAndIndex<T>(ref T emitter, BoundArrayAccessExpression access, SyntaxNode syntax,
        out EmissionType storage) where T : LinearArrayEmitter
    {
        storage = default;
        if (access.Receiver.Type is not { } receiverType || !LinearArrays.TryStorage(types, receiverType, out storage) ||
            LinearArrays.SingleIndex(access.Indices) is not { } index)
            return emitter.RejectArray("only supported vectors with one index", syntax);
        if (index.Type is not { } indexType)
            return emitter.RejectArray("only Int32 or System.Index vector indexes", syntax);
        if (indexType.SpecialType == SpecialType.System_Int32)
            return emitter.ArrayValue(access.Receiver, null) && emitter.ArrayValue(index, null);

        if (index is BoundIndexExpression direct)
        {
            if (!emitter.ArrayValue(access.Receiver, null)) return false;
            if (direct.IsFromEnd)
            {
                builder.Emit(LinearInstructionKind.Duplicate, syntax);
                builder.Emit(LinearInstructionKind.ArrayLength, syntax);
            }
            if (!emitter.ArrayValue(direct.Value, null)) return false;
            if (direct.IsFromEnd) builder.Emit(LinearInstructionKind.Subtract, syntax);
            return true;
        }
        if (LinearArrays.OffsetMethod(indexType) is not { } getOffset || !members.SupportsInstanceCall(getOffset))
            return emitter.RejectArray("only Int32 or System.Index vector indexes", syntax);
        if (!emitter.ArrayValue(access.Receiver, null)) return false;
        var slot = LinearArrays.SaveReceiver(builder, locals, storage, syntax);
        if (!emitter.ArrayIndexReceiver(index, syntax)) return false;
        LinearArrays.EmitOffset(builder, slot, getOffset, syntax);
        return true;
    }

    internal bool Read<T>(ref T emitter, BoundArrayAccessExpression access, SyntaxNode syntax,
        bool address) where T : LinearArrayEmitter
    {
        var target = types.Capabilities;
        if (address && (target?.AllowsManagedReferences != true || !target.Allows(LinearInstructionKind.ElementAddress)))
            return emitter.RejectArray("target does not support array element addresses", syntax);
        if (!ReceiverAndIndex(ref emitter, access, syntax, out _)) return false;
        var kind = address ? LinearInstructionKind.ElementAddress : LinearInstructionKind.LoadElement;
        builder.Add(new(kind, syntax, Type: access.ElementType));
        return true;
    }

    internal bool Store<T>(ref T emitter, BoundArrayAssignmentExpression assignment, SyntaxNode accessSyntax,
        SyntaxNode syntax, bool atStatementBoundary) where T : LinearArrayEmitter
    {
        if (!ReceiverAndIndex(ref emitter, assignment.Left, accessSyntax, out var arrayStorage)) return false;
        var element = assignment.Left.ElementType;
        if (atStatementBoundary)
        {
            // Empty the stack before a possible early exit in the value.
            if (!types.TryType(services.GetSpecialType(SpecialType.System_Int32), false, out var indexStorage))
                return emitter.RejectArray("unsupported array assignment storage", syntax);
            var indexSlot = LinearOperands.Store(builder, locals, indexStorage, syntax);
            var arraySlot = LinearOperands.Store(builder, locals, arrayStorage, syntax);
            if (!emitter.SpillArrayValue(assignment.Right, element, out var valueSlot)) return false;
            LinearOperands.ReloadArrayStore(builder, syntax, arraySlot, indexSlot, valueSlot);
        }
        else if (!emitter.ArrayValue(assignment.Right, element)) return false;
        builder.Add(new(LinearInstructionKind.StoreElement, syntax, Type: element));
        return true;
    }

    internal bool Create<T>(ref T emitter, BoundArrayCreationExpression creation, SyntaxNode syntax) where T : LinearArrayEmitter
    {
        if (!emitter.ArrayValue(creation.Length, null)) return false;
        builder.Add(new(LinearInstructionKind.NewArray, syntax, Type: creation.ArrayType.ElementType));
        return true;
    }

    internal bool Literal<T>(ref T emitter, ArrayTypeSymbol type, IEnumerable<BoundExpression> values,
        SyntaxNode syntax) where T : LinearArrayEmitter
    {
        var elements = LinearArrays.LiteralElements(values, out var comprehension);
        if (comprehension is not null)
            return RangeArray(ref emitter, type, comprehension, syntax);
        if (elements is null)
            return emitter.RejectArray("array spreads/mixed comprehensions", syntax);
        var element = type.ElementType;
        var count = elements.Count;
        builder.Emit(LinearInstructionKind.Constant, syntax, count);
        builder.Add(new(LinearInstructionKind.NewArray, syntax, Type: element));
        for (var i = 0; i < count; i++)
        {
            builder.Emit(LinearInstructionKind.Duplicate, syntax);
            builder.Emit(LinearInstructionKind.Constant, syntax, i);
            if (!emitter.ArrayValue(elements[i], element)) return false;
            builder.Add(new(LinearInstructionKind.StoreElement, syntax, Type: element));
        }
        return true;
    }

    private bool RangeArray<T>(ref T emitter, ArrayTypeSymbol type, BoundCollectionComprehensionExpression comprehension,
        SyntaxNode syntax) where T : LinearArrayEmitter
    {
        var target = types.Capabilities;
        if (comprehension.Source is not BoundRangeExpression range)
            return emitter.RejectArray("array comprehension requires an unfiltered constant Int32 range", syntax);
        var dynamicBounds = range.Left?.Value is not BoundLiteralExpression || range.Right?.Value is not BoundLiteralExpression;
        var message = dynamicBounds
            ? "array comprehension requires an unfiltered Int32 range"
            : "array comprehension requires an unfiltered constant Int32 range";
        if (target?.AllowsArrays != true || !target.AllowsRangeEnumeration ||
            comprehension.Condition is not null || comprehension.IterationLocal.Type.SpecialType != SpecialType.System_Int32 ||
            range.Left is not { IsFromEnd: false } left || range.Right is not { IsFromEnd: false } right ||
            !types.TryType(type, false, out var arrayType))
            return emitter.RejectArray(message, syntax);

        if (dynamicBounds)
        {
            if (!target.Allows(LinearInstructionKind.CheckedConvert) ||
                left.Value.Type?.SpecialType != SpecialType.System_Int32 || right.Value.Type?.SpecialType != SpecialType.System_Int32)
                return emitter.RejectArray(message, syntax);
            // Evaluate both endpoints once, left-to-right, before allocating the array.
            var first = locals.Reserve(new(Primitive: EmissionPrimitiveType.Int32));
            if (!emitter.ArrayValue(left.Value, null)) return false;
            builder.Emit(LinearInstructionKind.StoreLocal, syntax, first);
            if (!emitter.ArrayValue(right.Value, null)) return false;
            var length = LinearRangeArray.EmitLength(builder, locals, services, syntax, first, range.IsUpperExclusive);
            return RangeSelector(ref emitter, type, comprehension, syntax, arrayType, first, length, true);
        }

        if (left.Value is not BoundLiteralExpression { Value: int start } ||
            right.Value is not BoundLiteralExpression { Value: int end })
            return emitter.RejectArray(message, syntax);
        if (!LinearRangeArray.TryLength(start, end, range.IsUpperExclusive, out var count))
            return emitter.RejectArray("array comprehension cardinality exceeds Int32", syntax);
        return RangeSelector(ref emitter, type, comprehension, syntax, arrayType, start, count, false);
    }

    private bool RangeSelector<T>(ref T emitter, ArrayTypeSymbol type, BoundCollectionComprehensionExpression comprehension,
        SyntaxNode syntax, EmissionType arrayType, int first, int length, bool fromLocals) where T : LinearArrayEmitter
    {
        var element = type.ElementType;
        var plan = LinearRangeArray.Start(builder, locals, syntax, arrayType, element,
            comprehension.IterationLocal, first, length, fromLocals);
        var success = emitter.ArrayValue(comprehension.Selector, element);
        locals.Unbind(comprehension.IterationLocal);
        if (success)
            plan.Finish(builder, syntax, element);
        return success;
    }
}
