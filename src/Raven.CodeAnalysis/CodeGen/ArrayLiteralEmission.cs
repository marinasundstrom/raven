using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ArrayLiteralEmission
{
    private static readonly MethodInfo Copy = typeof(Array).GetMethod(nameof(Array.Copy),
        [typeof(Array), typeof(int), typeof(Array), typeof(int), typeof(int)])
        ?? throw new InvalidOperationException("Failed to resolve Array.Copy(Array, int, Array, int, int).");

    internal static void Emit(ExpressionGenerator host, TypeSymbol elementType, IEnumerable<BoundExpression> values)
    {
        var items = values as IReadOnlyList<BoundExpression> ?? values.ToArray();
        var spreads = 0;
        var canCopy = true;
        var hasNonLiteral = false;
        for (var i = 0; i < items.Count; i++)
        {
            if (items[i] is not BoundSpreadElement spread)
            {
                if (items[i] is not BoundLiteralExpression)
                    hasNonLiteral = true;
                continue;
            }

            // Sizing evaluates the spread sources before filling the array. Only
            // literals may move past a spread, and later calls could mutate earlier arrays.
            if (hasNonLiteral || (spreads != 0 && spread.Expression is not (BoundLocalAccess or BoundParameterAccess)) ||
                MatchingArray(spread, elementType) is null)
                canCopy = false;
            spreads++;
        }

        if (spreads == 0)
        {
            var il = host.ILGenerator;
            il.Emit(OpCodes.Ldc_I4, items.Count);
            il.Emit(OpCodes.Newarr, host.ResolveClrType(elementType));
            for (var i = 0; i < items.Count; i++)
            {
                if (CollectionEvaluation.MayEnumerate(items[i]))
                {
                    var array = il.DeclareLocal(host.ResolveClrType(host.Compilation.CreateArrayTypeSymbol(elementType)));
                    var item = il.DeclareLocal(host.ResolveClrType(elementType));
                    il.Emit(OpCodes.Stloc, array);
                    host.EmitExpression(items[i]);
                    il.Emit(OpCodes.Stloc, item);
                    il.Emit(OpCodes.Ldloc, array);
                    il.Emit(OpCodes.Dup);
                    il.Emit(OpCodes.Ldc_I4, i);
                    il.Emit(OpCodes.Ldloc, item);
                    ArrayAccessEmission.Store(host, elementType);
                    continue;
                }

                il.Emit(OpCodes.Dup);
                il.Emit(OpCodes.Ldc_I4, i);
                host.EmitExpression(items[i]);
                ArrayAccessEmission.Store(host, elementType);
            }
        }
        else if (canCopy)
        {
            EmitCopies(host, elementType, items, spreads);
        }
        else
        {
            var definition = host.Compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")
                ?? throw new InvalidOperationException("Missing System.Collections.Generic.List<T>.");
            var list = (NamedTypeSymbol)definition.Construct(elementType);
            EmitItems(host, list, elementType, items, items.Count - spreads);
            var toArray = list.GetMembers("ToArray").OfType<MethodSymbol>().First(m => m.Parameters.IsEmpty);
            host.ILGenerator.Emit(OpCodes.Callvirt, host.GetMethodInfo(toArray));
        }
    }

    private static ArrayTypeSymbol? MatchingArray(BoundSpreadElement spread, TypeSymbol elementType)
        => spread.Expression.Type is ArrayTypeSymbol { IsSZArray: true } array &&
            SymbolEqualityComparer.Default.Equals(array.ElementType, elementType) ? array : null;

    private static void EmitCopies(ExpressionGenerator host, TypeSymbol elementType, IReadOnlyList<BoundExpression> items, int spreads)
    {
        var il = host.ILGenerator;
        var sources = new IILocal[spreads];
        var arrayType = host.ResolveClrType(host.Compilation.CreateArrayTypeSymbol(elementType));
        var length = il.DeclareLocal(typeof(int));
        il.Emit(OpCodes.Ldc_I4, items.Count - spreads);
        il.Emit(OpCodes.Stloc, length);
        var next = 0;
        for (var i = 0; i < items.Count; i++)
        {
            if (items[i] is not BoundSpreadElement spread)
                continue;

            var source = il.DeclareLocal(arrayType);
            sources[next++] = source;
            host.EmitExpression(spread.Expression);
            il.Emit(OpCodes.Stloc, source);
            Advance(host, length, source);
        }

        var result = il.DeclareLocal(arrayType);
        il.Emit(OpCodes.Ldloc, length);
        il.Emit(OpCodes.Newarr, host.ResolveClrType(elementType));
        il.Emit(OpCodes.Stloc, result);

        var offset = il.DeclareLocal(typeof(int));
        il.Emit(OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Stloc, offset);
        next = 0;
        for (var i = 0; i < items.Count; i++)
        {
            var item = items[i];
            if (item is BoundSpreadElement)
            {
                var source = sources[next++];
                il.Emit(OpCodes.Ldloc, source);
                il.Emit(OpCodes.Ldc_I4_0);
                il.Emit(OpCodes.Ldloc, result);
                il.Emit(OpCodes.Ldloc, offset);
                il.Emit(OpCodes.Ldloc, source);
                il.Emit(OpCodes.Ldlen);
                il.Emit(OpCodes.Conv_I4);
                il.Emit(OpCodes.Call, Copy);
                if (i + 1 < items.Count)
                    Advance(host, offset, source);
            }
            else
            {
                il.Emit(OpCodes.Ldloc, result);
                il.Emit(OpCodes.Ldloc, offset);
                host.EmitExpression(item);
                ArrayAccessEmission.Store(host, elementType);
                if (i + 1 < items.Count)
                {
                    il.Emit(OpCodes.Ldloc, offset);
                    il.Emit(OpCodes.Ldc_I4_1);
                    il.Emit(OpCodes.Add);
                    il.Emit(OpCodes.Stloc, offset);
                }
            }
        }
        il.Emit(OpCodes.Ldloc, result);
    }

    private static void Advance(Generator host, IILocal total, IILocal source)
    {
        var il = host.ILGenerator;
        il.Emit(OpCodes.Ldloc, total);
        il.Emit(OpCodes.Ldloc, source);
        il.Emit(OpCodes.Ldlen);
        il.Emit(OpCodes.Conv_I4);
        il.Emit(OpCodes.Add_Ovf);
        il.Emit(OpCodes.Stloc, total);
    }

    internal static void EmitList(ExpressionGenerator host, NamedTypeSymbol list, TypeSymbol elementType, IEnumerable<BoundExpression> values)
    {
        var items = values as IReadOnlyList<BoundExpression> ?? values.ToArray();
        var capacity = 0;
        for (var i = 0; i < items.Count; i++)
            if (items[i] is not BoundSpreadElement)
                capacity++;
        EmitItems(host, list, elementType, items, capacity);
    }

    private static void EmitItems(ExpressionGenerator host, NamedTypeSymbol list, TypeSymbol elementType,
        IReadOnlyList<BoundExpression> items, int capacity)
    {
        var il = host.ILGenerator;
        var ctor = list.Constructors.FirstOrDefault(c => !c.IsStatic && c.Parameters is [{ Type.SpecialType: SpecialType.System_Int32 }])
            ?? list.Constructors.First(c => !c.IsStatic && c.Parameters.IsEmpty);
        if (!ctor.Parameters.IsEmpty)
            il.Emit(OpCodes.Ldc_I4, capacity);
        il.Emit(OpCodes.Newobj, host.GetConstructorInfo(ctor));
        var local = il.DeclareLocal(host.ResolveClrType(list));
        il.Emit(OpCodes.Stloc, local);
        var add = host.GetMethodInfo(list.GetMembers("Add").OfType<MethodSymbol>().First(m => m.Parameters.Length == 1));
        var insertion = new CollectionInsertion(host, local, list, elementType, add, OpCodes.Callvirt, null);
        var range = capacity == items.Count ? null : list.GetMembers("AddRange").OfType<MethodSymbol>()
            .FirstOrDefault(m => !m.IsStatic && m.Parameters is [{ Type: NamedTypeSymbol parameter }] &&
                parameter.OriginalDefinition?.ToFullyQualifiedMetadataName() == "System.Collections.Generic.IEnumerable`1");
        var addRange = range is null ? null : host.GetMethodInfo(range);
        for (var i = 0; i < items.Count; i++)
        {
            var item = items[i];
            if (item is BoundSpreadElement spread && addRange is not null &&
                MatchingArray(spread, elementType) is { } array)
            {
                // Enter the spread's protected region before loading the AddRange receiver.
                if (BoundNodeFacts.RequiresEmptyStack(spread.Expression))
                {
                    host.EmitExpression(spread.Expression);
                    var source = AssignmentEmission.Save(host, host.ResolveClrType(array));
                    il.Emit(OpCodes.Ldloc, local);
                    il.Emit(OpCodes.Ldloc, source);
                }
                else
                {
                    il.Emit(OpCodes.Ldloc, local);
                    host.EmitExpression(spread.Expression);
                }
                il.Emit(OpCodes.Callvirt, addRange);
            }
            else
            {
                insertion.Emit(item);
            }
        }
        il.Emit(OpCodes.Ldloc, local);
    }
}
