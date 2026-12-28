using System;
using System.Linq;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal readonly struct ComprehensionEmission(ExpressionGenerator host, CollectionInsertion insertion,
    BoundExpression? condition, BoundExpression selector, TypeSymbol element, DictionaryComprehensionBinding? dictionary)
{
    internal static void Emit(ExpressionGenerator host, BoundCollectionComprehensionExpression node)
    {
        var definition = host.Compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")
            ?? throw new InvalidOperationException("Missing List<T>.");
        var list = (NamedTypeSymbol)definition.Construct(node.ElementType);
        CollectionLiteralEmission.Construct(host, list);
        var il = host.ILGenerator;
        var local = il.DeclareLocal(host.ResolveClrType(list));
        il.Emit(OpCodes.Stloc, local);
        var add = list.GetMembers("Add").OfType<MethodSymbol>().First(m => m.Parameters.Length == 1);
        var append = new CollectionInsertion(host, local, list, node.ElementType, host.GetMethodInfo(add), OpCodes.Callvirt, null);
        var emission = new ComprehensionEmission(host, append, node.Condition, node.Selector, node.ElementType, null);
        emission.Loop(node.Source, node.IterationLocal);
        il.Emit(OpCodes.Ldloc, local);
        var toArray = list.GetMembers("ToArray").OfType<MethodSymbol>().First(m => m.Parameters.IsEmpty);
        il.Emit(OpCodes.Callvirt, host.GetMethodInfo(toArray));
    }

    internal static void EmitDictionary(ExpressionGenerator host, CollectionInsertion insertion, DictionaryComprehensionBinding node)
    {
        var emission = new ComprehensionEmission(host, insertion, node.Condition, node.ValueSelector, node.ValueType, node);
        emission.Loop(node.Source, node.IterationLocal);
    }

    private void Loop(BoundExpression source, LocalSymbol variable)
    {
        var scope = new Scope(host);
        var local = host.ILGenerator.DeclareLocal(host.ResolveClrType(variable.Type));
        scope.AddLocal(variable, local);
        if (source is BoundRangeExpression range)
        {
            Range(scope, local, variable.Type.UnwrapLiteralType() ?? variable.Type, range);
            return;
        }

        var loop = CollectionEnumeration.Begin(host, source);
        if (loop.IsProtected)
            scope.EnterExceptionRegion(host.MethodBodyGenerator.GetOrCreateReturnLabel());
        loop.Current(variable.Type);
        host.ILGenerator.Emit(OpCodes.Stloc, local);
        Body(scope, loop.Start);
        loop.End();
    }

    private void Body(Scope scope, ILLabel next)
    {
        if (condition is not null)
        {
            new ExpressionGenerator(scope, condition, EmitContext.Value).Emit2();
            host.ILGenerator.Emit(OpCodes.Brfalse, next);
        }

        insertion.Receiver();
        if (dictionary is not null)
            Select(scope, dictionary.KeySelector, dictionary.KeyType);
        Select(scope, selector, element);
        insertion.Add();
    }

    private void Select(Scope scope, BoundExpression value, TypeSymbol target)
    {
        new ExpressionGenerator(scope, value, EmitContext.Value).Emit2();
        if (value.Type is { } source && ValueConversionEmission.ShouldBoxForReferenceTarget(source, target))
            host.ILGenerator.Emit(OpCodes.Box, host.ResolveClrType(source));
    }

    private void Range(Scope scope, IILocal local, TypeSymbol type, BoundRangeExpression range)
    {
        var il = host.ILGenerator;
        var clr = host.ResolveClrType(type);
        var left = range.Left?.Value ?? throw new InvalidOperationException("Range comprehension requires a start value.");
        var right = range.Right?.Value ?? throw new InvalidOperationException("Range comprehension requires an end value.");
        var current = ForLoopEmission.EmitBound(scope, clr, left);
        var last = ForLoopEmission.EmitBound(scope, clr, right);
        var step = il.DeclareLocal(clr);
        One(il, type.SpecialType);
        il.Emit(OpCodes.Stloc, step);

        var start = il.DefineLabel();
        var next = il.DefineLabel();
        var end = il.DefineLabel();
        il.MarkLabel(start);
        ForLoopEmission.EmitRangeExit(il, type.SpecialType, current, last, end, true, range.IsUpperExclusive);
        il.Emit(OpCodes.Ldloc, current);
        il.Emit(OpCodes.Stloc, local);
        Body(scope, next);

        il.MarkLabel(next);
        // Stop at an inclusive maximum before incrementing, even when the filter rejected it.
        if (!range.IsUpperExclusive)
            ForLoopEmission.EmitRangeExit(il, type.SpecialType, current, last, end, true, true);
        host.EmitRangeLoopIncrement(type, current, step, end);
        il.Emit(OpCodes.Br, start);
        il.MarkLabel(end);
    }

    private static void One(IILBuilder il, SpecialType kind)
    {
        switch (kind)
        {
            case SpecialType.System_Int64:
                il.Emit(OpCodes.Ldc_I8, 1L);
                break;
            case SpecialType.System_UInt64:
                il.Emit(OpCodes.Ldc_I8, 1L);
                il.Emit(OpCodes.Conv_U8);
                break;
            case SpecialType.System_Single:
                il.Emit(OpCodes.Ldc_R4, 1f);
                break;
            case SpecialType.System_Double:
                il.Emit(OpCodes.Ldc_R8, 1d);
                break;
            case SpecialType.System_Decimal:
                il.Emit(OpCodes.Ldc_I4_1);
                il.Emit(OpCodes.Newobj, typeof(decimal).GetConstructor([typeof(int)])
                    ?? throw new InvalidOperationException("Failed to resolve decimal(int) constructor."));
                break;
            default:
                il.Emit(OpCodes.Ldc_I4_1);
                break;
        }
    }
}

internal readonly struct CollectionEnumeration(ExpressionGenerator host, IILocal iterator, TypeSymbol type, ILLabel start, ILLabel end,
    MethodSymbol? dispose, bool runtimeCheck)
{
    internal ILLabel Start => start;
    internal bool IsProtected => dispose is not null;

    internal static CollectionEnumeration Begin(ExpressionGenerator host, BoundExpression source)
    {
        var il = host.ILGenerator;
        host.EmitExpression(source);
        if (source.Type is { } input && (input is TypeParameterSymbol || input.IsValueType))
            il.Emit(OpCodes.Box, host.ResolveClrType(input));

        var enumerable = host.Compilation.GetTypeByMetadataName("System.Collections.IEnumerable")
            ?? throw new InvalidOperationException("Missing IEnumerable.");
        il.Emit(OpCodes.Castclass, host.ResolveClrType(enumerable));
        var get = enumerable.GetMembers("GetEnumerator").OfType<MethodSymbol>().First();
        il.Emit(OpCodes.Callvirt, host.GetMethodInfo(get));
        var type = get.ReturnType;
        var iterator = il.DeclareLocal(host.ResolveClrType(type));
        il.Emit(OpCodes.Stloc, iterator);

        var dispose = EnumeratorCleanup.Resolve(host.Compilation, type, out var runtimeCheck);
        if (dispose is not null)
            il.BeginExceptionBlock();

        var start = il.DefineLabel();
        var end = il.DefineLabel();
        il.MarkLabel(start);
        var move = type.GetMembers("MoveNext").OfType<MethodSymbol>().First();
        il.Emit(OpCodes.Ldloc, iterator);
        il.Emit(OpCodes.Callvirt, host.GetMethodInfo(move));
        il.Emit(OpCodes.Brfalse, end);
        return new CollectionEnumeration(host, iterator, type, start, end, dispose, runtimeCheck);
    }

    internal void Current(TypeSymbol item)
    {
        var getter = type.GetMembers("Current").OfType<PropertySymbol>().First().GetMethod
            ?? throw new InvalidOperationException("Missing IEnumerator.Current getter.");
        var il = host.ILGenerator;
        il.Emit(OpCodes.Ldloc, iterator);
        il.Emit(OpCodes.Callvirt, host.GetMethodInfo(getter));
        il.Emit(item is TypeParameterSymbol || item.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, host.ResolveClrType(item));
    }

    internal void End()
    {
        host.ILGenerator.Emit(OpCodes.Br, start);
        host.ILGenerator.MarkLabel(end);
        if (dispose is not null)
            EnumeratorCleanup.Finish(host, iterator, type, dispose, runtimeCheck);
    }
}
