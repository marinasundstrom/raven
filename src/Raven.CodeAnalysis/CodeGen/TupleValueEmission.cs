using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TupleValueEmission
{
    internal static void Emit(ExpressionGenerator host, BoundTupleExpression node)
    {
        var tuple = (NamedTypeSymbol)node.Type!;
        var items = node.Elements as IReadOnlyList<BoundExpression> ?? node.Elements.ToArray();
        var last = items.Count - 1;
        while (last > 0 && !BoundNodeFacts.RequiresEmptyStack(items[last]))
            last--;

        // Keep the stack empty through the last element that can branch out or enter a protected region.
        var index = 0;
        if (last > 0)
        {
            var slots = new IILocal[last + 1];
            var fields = tuple.TupleElements;
            for (; index <= last; index++)
            {
                var item = items[index];
                var type = fields.Length == items.Count ? fields[index].Type : item.Type!;
                host.EmitPreservedValue(item);
                slots[index] = AssignmentEmission.Save(host, host.ResolveClrType(type));
            }
            foreach (var slot in slots)
                host.ILGenerator.Emit(OpCodes.Ldloc, slot);
        }
        for (; index < items.Count; index++)
            host.EmitPreservedValue(items[index]);

        var owner = tuple.UnderlyingTupleType ?? tuple;
        Stack<MethodSymbol>? outer = null;
        while (TupleStorageLayout.HasRest(owner))
        {
            outer ??= new Stack<MethodSymbol>();
            outer.Push(Constructor(owner));
            owner = (NamedTypeSymbol)owner.TypeArguments[7];
        }
        host.ILGenerator.Emit(OpCodes.Newobj, host.GetConstructorInfo(Constructor(owner)));
        if (outer is not null)
            foreach (var constructor in outer)
                host.ILGenerator.Emit(OpCodes.Newobj, host.GetConstructorInfo(constructor));
    }

    private static MethodSymbol Constructor(NamedTypeSymbol owner)
    {
        foreach (var member in owner.GetMembers(".ctor"))
            if (member is MethodSymbol method && method.Parameters.Length == owner.Arity)
                return method;

        throw new InvalidOperationException($"Missing tuple constructor on '{owner}'.");
    }
}
