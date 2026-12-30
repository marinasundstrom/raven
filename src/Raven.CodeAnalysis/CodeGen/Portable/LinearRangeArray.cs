using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// State needed across recursive lowering of the selector.
internal readonly record struct LinearRangeArray(int Array, int Position, int Begin, int Done)
{
    internal static bool TryLength(int first, int last, bool upperExclusive, out int length)
    {
        long count = (long)last - first + (upperExclusive ? 0 : 1);
        length = 0;
        if (count > int.MaxValue)
            return false;
        if (count > 0)
            length = (int)count;
        return true;
    }

    // The end value is on the stack. Subtract in Int64 before checking the array length.
    internal static int EmitLength(LinearBodyBuilder builder, LinearBodyLocals locals, IntrinsicTypeServices services,
        SyntaxNode syntax, int first, bool upperExclusive)
    {
        var length = locals.Reserve(new(Primitive: EmissionPrimitiveType.Int32));
        var wideLength = locals.Reserve(new(Primitive: EmissionPrimitiveType.Int64));
        builder.Emit(LinearInstructionKind.Convert64, syntax);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, first);
        builder.Emit(LinearInstructionKind.Convert64, syntax);
        builder.Emit(LinearInstructionKind.Subtract, syntax);
        if (!upperExclusive)
        {
            builder.Add(new(LinearInstructionKind.Constant64, syntax, Long: 1));
            builder.Emit(LinearInstructionKind.Add, syntax);
        }
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, wideLength);
        var nonempty = builder.DefineLabel();
        var allocate = builder.DefineLabel();
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, wideLength);
        builder.Add(new(LinearInstructionKind.Constant64, syntax, Long: 0));
        builder.Emit(LinearInstructionKind.Greater, syntax);
        builder.Emit(LinearInstructionKind.BranchTrue, syntax, nonempty);
        builder.Emit(LinearInstructionKind.Constant, syntax, 0);
        builder.Emit(LinearInstructionKind.Branch, syntax, allocate);
        builder.Emit(LinearInstructionKind.Label, syntax, nonempty);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, wideLength);
        LinearNumeric.EmitConversion(builder, services, SpecialType.System_Int64, SpecialType.System_Int32, syntax, isChecked: true);
        builder.Emit(LinearInstructionKind.Label, syntax, allocate);
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, length);
        return length;
    }

    // First and length are either immediate values or local slots.
    internal static LinearRangeArray Start(LinearBodyBuilder builder, LinearBodyLocals locals, SyntaxNode syntax,
        EmissionType arrayType, TypeSymbol elementType, LocalSymbol iterationLocal, int first, int length, bool fromLocals)
    {
        var source = fromLocals ? LinearInstructionKind.LoadLocal : LinearInstructionKind.Constant;
        var position = locals.Reserve(new(Primitive: EmissionPrimitiveType.Int32));
        var iteration = locals.Reserve(new(Primitive: EmissionPrimitiveType.Int32));
        var array = locals.Reserve(arrayType);
        builder.Emit(source, syntax, length);
        builder.Add(new(LinearInstructionKind.NewArray, syntax, Type: elementType));
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, array);
        builder.Emit(LinearInstructionKind.Constant, syntax, 0);
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, position);
        locals.Bind(iterationLocal, iteration);
        var begin = builder.DefineLabel();
        var done = builder.DefineLabel();
        builder.Emit(LinearInstructionKind.Label, syntax, begin);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, position);
        builder.Emit(source, syntax, length);
        builder.Emit(LinearInstructionKind.Less, syntax);
        builder.Emit(LinearInstructionKind.BranchFalse, syntax, done);
        // Derive the value from position so an inclusive Int32.MaxValue is never incremented.
        builder.Emit(source, syntax, first);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, position);
        builder.Emit(LinearInstructionKind.Add, syntax);
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, iteration);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, array);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, position);
        return new(array, position, begin, done);
    }

    internal void Finish(LinearBodyBuilder builder, SyntaxNode syntax, TypeSymbol elementType)
    {
        builder.Add(new(LinearInstructionKind.StoreElement, syntax, Type: elementType));
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, Position);
        builder.Emit(LinearInstructionKind.Constant, syntax, 1);
        builder.Emit(LinearInstructionKind.Add, syntax);
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, Position);
        builder.Emit(LinearInstructionKind.Branch, syntax, Begin);
        builder.Emit(LinearInstructionKind.Label, syntax, Done);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, Array);
    }
}
