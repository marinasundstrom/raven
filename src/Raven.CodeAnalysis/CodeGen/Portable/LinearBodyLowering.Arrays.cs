using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering
{
    private bool SupportedArray(TypeSymbol type) => LinearArrays.TryStorage(bodyTypes, type, out _);

    private bool ArrayReceiverAndIndex(BoundArrayAccessExpression access, out EmissionType storage)
    {
        if (!LinearArrays.TryStorage(bodyTypes, access.Receiver.Type, out storage) ||
            LinearArrays.SingleIndex(access.Indices) is not { } index)
            return Reject("only supported vectors with one index", Syntax(access));
        if (index.Type.SpecialType == SpecialType.System_Int32)
            return LowerValue(access.Receiver) && LowerValue(index);

        var syntax = Syntax(access);
        if (index is BoundIndexExpression direct)
        {
            if (!LowerValue(access.Receiver)) return false;
            if (direct.IsFromEnd)
            {
                Add(LinearInstructionKind.Duplicate, syntax);
                Add(LinearInstructionKind.ArrayLength, syntax);
            }
            if (!LowerValue(direct.Value)) return false;
            if (direct.IsFromEnd) Add(LinearInstructionKind.Subtract, syntax);
            return true;
        }
        if (LinearArrays.OffsetMethod(index.Type) is not { } getOffset || !memberAccess.SupportsInstanceCall(getOffset))
            return Reject("only Int32 or System.Index vector indexes", syntax);
        if (!LowerValue(access.Receiver)) return false;
        var slot = LinearArrays.SaveReceiver(instructions, locals, storage, syntax);
        if (!TemporaryReceiver(index, syntax)) return false;
        LinearArrays.EmitOffset(instructions, slot, getOffset, syntax);
        return true;
    }

    private bool ArrayElementAddress(BoundArrayAccessExpression access)
    {
        if (capabilities?.AllowsManagedReferences != true ||
            !capabilities.Allows(LinearInstructionKind.ElementAddress))
            return Reject("target does not support array element addresses", Syntax(access));
        if (!ArrayReceiverAndIndex(access, out _)) return false;
        instructions.Add(new(LinearInstructionKind.ElementAddress, Syntax(access), Type: access.ElementType));
        return true;
    }

    private bool ArrayLiteral(ArrayTypeSymbol type, IEnumerable<BoundExpression> values, SyntaxNode syntax)
    {
        var elements = LinearArrays.LiteralElements(values, out var comprehension);
        if (comprehension is not null)
            return ConstantRangeArray(type, comprehension, syntax);
        if (elements is null)
            return Reject("array spreads/mixed comprehensions", syntax);
        Add(LinearInstructionKind.Constant, syntax, elements.Count);
        instructions.Add(new(LinearInstructionKind.NewArray, syntax, Type: type.ElementType));
        for (int i = 0; i < elements.Count; i++)
        {
            Add(LinearInstructionKind.Duplicate, syntax);
            Add(LinearInstructionKind.Constant, syntax, i);
            if (!LowerValue(elements[i], type.ElementType)) return false;
            instructions.Add(new(LinearInstructionKind.StoreElement, syntax, Type: type.ElementType));
        }
        return true;
    }
    private bool ConstantRangeArray(ArrayTypeSymbol type, BoundCollectionComprehensionExpression comprehension, SyntaxNode syntax)
    {
        if (comprehension.Source is BoundRangeExpression dynamicRange &&
            (dynamicRange.Left?.Value is not BoundLiteralExpression || dynamicRange.Right?.Value is not BoundLiteralExpression))
            return DynamicRangeArray(type, comprehension, dynamicRange, syntax);
        // A known cardinality needs no collection builder or target-specific
        // helper. Keep other shapes rejected until their ownership is lowered.
        if (capabilities?.AllowsArrays != true || capabilities.AllowsRangeEnumeration != true ||
            comprehension.Condition is not null ||
            comprehension.IterationLocal.Type.SpecialType != SpecialType.System_Int32 ||
            comprehension.Source is not BoundRangeExpression
            {
                Left: { IsFromEnd: false, Value: BoundLiteralExpression { Value: int start } },
                Right: { IsFromEnd: false, Value: BoundLiteralExpression { Value: int end } }
            } range || !TryType(type, false, out var arrayType))
            return Reject("array comprehension requires an unfiltered constant Int32 range", syntax);
        if (!LinearRangeArray.TryLength(start, end, range.IsUpperExclusive, out var length))
            return Reject("array comprehension cardinality exceeds Int32", syntax);
        return RangeSelector(type, comprehension, syntax, arrayType, start, length, fromLocals: false);
    }

    private bool DynamicRangeArray(ArrayTypeSymbol type, BoundCollectionComprehensionExpression comprehension, BoundRangeExpression range, SyntaxNode syntax)
    {
        if (capabilities?.AllowsArrays != true || capabilities.AllowsRangeEnumeration != true ||
            capabilities.Allows(LinearInstructionKind.CheckedConvert) != true ||
            comprehension.Condition is not null || comprehension.IterationLocal.Type.SpecialType != SpecialType.System_Int32 ||
            range.Left is not { IsFromEnd: false, Value: { Type.SpecialType: SpecialType.System_Int32 } start } ||
            range.Right is not { IsFromEnd: false, Value: { Type.SpecialType: SpecialType.System_Int32 } end } ||
            !TryType(type, false, out var arrayType))
            return Reject("array comprehension requires an unfiltered Int32 range", syntax);
        var first = locals.Reserve(new(Primitive: EmissionPrimitiveType.Int32));
        // Evaluate both endpoints once, left-to-right, before allocating the array.
        if (!LowerValue(start)) return false;
        Add(LinearInstructionKind.StoreLocal, syntax, first);
        if (!LowerValue(end)) return false;
        var length = LinearRangeArray.EmitLength(instructions, locals, model.Compilation, syntax, first, range.IsUpperExclusive);
        return RangeSelector(type, comprehension, syntax, arrayType, first, length, fromLocals: true);
    }

    private bool RangeSelector(ArrayTypeSymbol type, BoundCollectionComprehensionExpression comprehension,
        SyntaxNode syntax, EmissionType arrayType, int first, int length, bool fromLocals)
    {
        var loop = LinearRangeArray.Start(instructions, locals, syntax, arrayType, type.ElementType,
            comprehension.IterationLocal, first, length, fromLocals);
        var success = LowerValue(comprehension.Selector, type.ElementType);
        locals.Unbind(comprehension.IterationLocal);
        if (success)
            loop.Finish(instructions, syntax, type.ElementType);
        return success;
    }
}
