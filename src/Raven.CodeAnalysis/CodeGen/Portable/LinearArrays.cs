using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal static class LinearArrays
{
    internal static bool TryStorage(LinearBodyTypes types, TypeSymbol type, out EmissionType storage)
    {
        storage = default;
        return type is ArrayTypeSymbol && types.TryType(type, false, out storage) &&
            types.Capabilities?.Allows(storage) != false;
    }

    internal static BoundExpression? SingleIndex(IEnumerable<BoundExpression> indices)
    {
        if (indices is IReadOnlyList<BoundExpression> list)
            return list.Count == 1 ? list[0] : null;

        BoundExpression? index = null;
        foreach (var item in indices)
        {
            if (index is not null)
                return null;
            index = item;
        }
        return index;
    }

    internal static MethodSymbol? OffsetMethod(TypeSymbol type)
    {
        if (type is not NamedTypeSymbol named || named.ToFullyQualifiedMetadataName() != "System.Index")
            return null;

        foreach (var member in named.GetMembers("GetOffset"))
        {
            if (member is MethodSymbol { IsStatic: false } method &&
                method.Parameters is [{ Type.SpecialType: SpecialType.System_Int32 }] &&
                method.ReturnType.SpecialType == SpecialType.System_Int32)
                return method;
        }
        return null;
    }

    // Keep the receiver for element access and save a copy for GetOffset(length).
    internal static int SaveReceiver(LinearBodyBuilder builder, LinearBodyLocals locals, EmissionType storage, SyntaxNode syntax)
    {
        var slot = locals.Reserve(storage);
        builder.Emit(LinearInstructionKind.Duplicate, syntax);
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, slot);
        return slot;
    }

    internal static void EmitOffset(LinearBodyBuilder builder, int slot, MethodSymbol method, SyntaxNode syntax)
    {
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, slot);
        builder.Emit(LinearInstructionKind.ArrayLength, syntax);
        builder.Emit(LinearBodyMembers.InstanceCallKind(method), syntax, method: method);
    }

    // Only a standalone comprehension (possibly spread) has its own range plan.
    internal static IReadOnlyList<BoundExpression>? LiteralElements(IEnumerable<BoundExpression> values,
        out BoundCollectionComprehensionExpression? comprehension)
    {
        comprehension = null;
        var elements = values as IReadOnlyList<BoundExpression> ?? values.ToArray();
        for (int i = 0; i < elements.Count; i++)
        {
            var item = elements[i];
            if (item is not (BoundSpreadElement or BoundCollectionComprehensionExpression))
                continue;
            if (elements.Count == 1)
                comprehension = (item is BoundSpreadElement spread ? spread.Expression : item) as BoundCollectionComprehensionExpression;
            return null;
        }
        return elements;
    }
}
