using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// Keep the leaf inline. Only nested assignments need a list of enclosing elements.
internal readonly struct LinearTuplePath(int root, EmissionType valueType, TupleTypeSymbol leaf, int leafPosition,
    List<(TupleTypeSymbol Owner, int Index)>? enclosing)
{
    internal static int IndexOf(TupleTypeSymbol tuple, FieldSymbol member)
    {
        var elements = tuple.TupleElements;
        var name = member.MetadataName;
        for (int i = 0; i < elements.Length; i++)
            if (elements[i].MetadataName == name)
                return i;
        return -1;
    }

    internal static string? Prepare(BoundFieldAssignmentExpression assignment, LinearBodyTypes types,
        LinearBodyLocals locals, out LinearTuplePath path)
    {
        path = default;
        const string invalidRoot = "structural tuple assignment requires a local-rooted element path";
        var receiver = assignment.Receiver;
        if (receiver?.Type is not TupleTypeSymbol leaf)
            return invalidRoot;
        int position = IndexOf(leaf, assignment.Field);
        if (position < 0)
            return "unknown structural tuple element";

        List<(TupleTypeSymbol Owner, int Index)>? parents = null;
        while (receiver is not BoundLocalAccess)
        {
            FieldSymbol member;
            switch (receiver)
            {
                case BoundFieldAccess access:
                    member = access.Field;
                    receiver = access.Receiver;
                    break;
                case BoundMemberAccessExpression { Member: FieldSymbol field } access:
                    member = field;
                    receiver = access.Receiver;
                    break;
                default:
                    return invalidRoot;
            }
            if (receiver?.Type is not TupleTypeSymbol owner)
                return invalidRoot;
            int index = IndexOf(owner, member);
            if (index < 0)
                return "unknown structural tuple element";
            (parents ??= []).Add((owner, index));
        }

        var local = ((BoundLocalAccess)receiver).Local;
        if (!local.IsMutable || !locals.TryGetSlot(local, out var slot) ||
            types.Capabilities?.Allows(LinearInstructionKind.StoreTupleElement) != true ||
            !types.TryType(assignment.Field.Type, false, out var storage))
            return "unsupported structural tuple storage";
        path = new(slot, storage, leaf, position, parents);
        return null;
    }

    internal void EmitStore(LinearBodyBuilder builder, LinearBodyLocals locals, SyntaxNode syntax)
    {
        // Reload the root after the RHS so its changes to sibling elements survive.
        var value = LinearOperands.Store(builder, locals, valueType, syntax);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, root);
        if (enclosing is not null)
        {
            for (int i = enclosing.Count - 1; i >= 0; i--)
            {
                var parent = enclosing[i];
                builder.Emit(LinearInstructionKind.Duplicate, syntax);
                builder.Add(new(LinearInstructionKind.LoadTupleElement, syntax, parent.Index, Type: parent.Owner));
            }
        }
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, value);
        builder.Add(new(LinearInstructionKind.StoreTupleElement, syntax, leafPosition, Type: leaf));
        if (enclosing is not null)
        {
            foreach (var parent in enclosing)
                builder.Add(new(LinearInstructionKind.StoreTupleElement, syntax, parent.Index, Type: parent.Owner));
        }
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, root);
    }
}
