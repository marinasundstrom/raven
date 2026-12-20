using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal static class LinearOperands
{
    internal static IReadOnlyList<BoundExpression> Indexed(IEnumerable<BoundExpression> values)
        => values as IReadOnlyList<BoundExpression> ?? values.ToArray();

    // Late rewrites can introduce method exits inside arguments. Evaluate those
    // arguments with an empty stack, preserving receiver and argument order.
    internal static bool NeedsSpill(MethodSymbol method, BoundExpression? receiver,
        IReadOnlyList<BoundExpression> arguments)
    {
        // A static call already evaluates its first argument on an empty stack.
        var start = method.IsStatic ? 1 : 0;
        if (arguments.Count <= start || start == 0 && receiver?.Type?.IsReferenceType != true)
            return false;
        ValueBlockFinder? finder = null;
        for (var i = start; i < arguments.Count; i++)
        {
            var argument = arguments[i];
            if (argument is BoundLiteralExpression or BoundLocalAccess or BoundParameterAccess or BoundDefaultValueExpression)
                continue;
            finder ??= new ValueBlockFinder();
            finder.VisitExpression(argument);
            if (!finder.Found) continue;
            foreach (var parameter in method.Parameters)
                if (parameter.RefKind != RefKind.None)
                    return false;
            return true;
        }
        return false;
    }

    private sealed class ValueBlockFinder : BoundTreeWalker
    {
        internal bool Found { get; private set; }

        public override void VisitBlockExpression(BoundBlockExpression node) => Found = true;

        public override void VisitFunctionExpression(BoundFunctionExpression node) { }
    }

    internal static bool TrySpillStorage(LinearBodyTypes types, TypeSymbol type, out EmissionType storage)
        => types.TryType(type, false, out storage) && !storage.IsByReference &&
            types.Capabilities?.Allows(storage) != false;

    internal static int Store(LinearBodyBuilder builder, LinearBodyLocals locals, EmissionType storage, SyntaxNode syntax)
    {
        var slot = locals.Reserve(storage);
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, slot);
        return slot;
    }

    internal static void ReloadArrayStore(LinearBodyBuilder builder, SyntaxNode syntax, int array, int index, int value)
    {
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, array);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, index);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, value);
    }
}
