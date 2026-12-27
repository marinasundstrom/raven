using System;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ForLoopEmission
{
    internal static void Emit(Generator host, BoundForStatement statement, ImmutableArray<LabelSymbol> labels)
    {
        var scope = new Scope(host);
        var il = host.ILGenerator;
        var begin = il.DefineLabel();
        var next = il.DefineLabel();
        var end = il.DefineLabel();
        scope.SetLoopTargets(end, next, labels);

        var iteration = statement.Iteration;
        if (iteration.Kind == ForIterationKind.Range)
        {
            EmitRange(scope, statement, begin, next, end);
        }
        else if (statement.Collection.Type is NamedTypeSymbol { Name: "Span" or "ReadOnlySpan" } span &&
                 span.TypeArguments.Length == 1 && span.ContainingNamespace?.ToDisplayString() == "System")
        {
            EmitIndexed(scope, statement, begin, next, end, span, span.TypeArguments[0], isSpan: true);
        }
        else if (iteration.Kind == ForIterationKind.Array)
        {
            var array = iteration.ArrayType ?? throw new InvalidOperationException("Missing array type for array iteration.");
            EmitIndexed(scope, statement, begin, next, end, array, array.ElementType, isSpan: false);
        }
        else if (iteration.Kind is ForIterationKind.Generic or ForIterationKind.NonGeneric)
        {
            EmitEnumerator(scope, statement, begin, next, end, labels);
        }
    }

    private static void EmitElement(Scope scope, LocalSymbol? variable, TypeSymbol source, TypeSymbol target)
    {
        var il = scope.ILGenerator;
        if (!SymbolEqualityComparer.Default.Equals(source, target))
        {
            var conversion = scope.Compilation.ClassifyConversion(source, target);
            if (conversion.Exists)
                scope.EmitConversion(source, target, conversion);
        }

        if (variable is null)
        {
            il.Emit(OpCodes.Pop);
            return;
        }

        var storage = il.DeclareLocal(scope.ResolveClrType(target));
        scope.AddLocal(variable, storage);
        il.Emit(OpCodes.Stloc, storage);
        var body = scope.MethodBodyGenerator;
        if (body.GetCapturedField(variable) is { } capture)
        {
            // Callbacks and direct reads must see the same iteration value.
            body.EmitLoadCaptureOwner(capture);
            il.Emit(OpCodes.Ldloc, storage);
            il.Emit(OpCodes.Stfld, capture.Field);
        }
    }

    private static void EmitIndexed(Scope scope, BoundForStatement statement, ILLabel begin, ILLabel next, ILLabel end,
        TypeSymbol collection, TypeSymbol element, bool isSpan)
    {
        var il = scope.ILGenerator;
        var clr = scope.ResolveClrType(collection);
        var item = scope.ResolveClrType(element);
        var data = EmitBound(scope, clr, statement.Collection);
        var index = il.DeclareLocal(typeof(int));
        il.Emit(OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Stloc, index);
        il.MarkLabel(begin);
        il.Emit(OpCodes.Ldloc, index);
        if (isSpan)
        {
            var length = clr.GetProperty("Length")?.GetMethod
                ?? throw new InvalidOperationException($"Missing Length getter on '{clr}'.");
            var getter = clr.GetProperty("Item")?.GetMethod
                ?? throw new InvalidOperationException($"Missing Item getter on '{clr}'.");
            il.Emit(OpCodes.Ldloca, data);
            il.Emit(OpCodes.Call, length);
            il.Emit(OpCodes.Bge, end);
            il.Emit(OpCodes.Ldloca, data);
            il.Emit(OpCodes.Ldloc, index);
            il.Emit(OpCodes.Call, getter);
            il.Emit(OpCodes.Ldobj, item);
        }
        else
        {
            il.Emit(OpCodes.Ldloc, data);
            il.Emit(OpCodes.Ldlen);
            il.Emit(OpCodes.Conv_I4);
            il.Emit(OpCodes.Bge, end);
            il.Emit(OpCodes.Ldloc, data);
            il.Emit(OpCodes.Ldloc, index);
            if (item.IsValueType || item.IsGenericParameter)
                il.Emit(OpCodes.Ldelem, item);
            else
                il.Emit(OpCodes.Ldelem_Ref);
        }

        EmitElement(scope, statement.Local, element, statement.Local?.Type ?? element);
        new StatementGenerator(scope, statement.Body).Emit();
        il.MarkLabel(next);
        il.Emit(OpCodes.Ldloc, index);
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Add);
        il.Emit(OpCodes.Stloc, index);
        il.Emit(OpCodes.Br, begin);
        il.MarkLabel(end);
    }

    internal static IILocal EmitBound(Scope scope, Type clr, BoundExpression expression)
    {
        var il = scope.ILGenerator;
        var local = il.DeclareLocal(clr);
        new ExpressionGenerator(scope, expression, EmitContext.Value).Emit();
        il.Emit(OpCodes.Stloc, local);
        return local;
    }

    private static void EmitRange(Scope scope, BoundForStatement statement, ILLabel begin, ILLabel next, ILLabel end)
    {
        var iteration = statement.Iteration;
        var start = iteration.RangeStart ?? iteration.Range?.Left?.Value
            ?? throw new InvalidOperationException("Range iteration requires a start value.");
        var limit = iteration.RangeEnd ?? iteration.Range?.Right?.Value
            ?? throw new InvalidOperationException("Range iteration requires an end value.");
        var stride = iteration.RangeStep ?? throw new InvalidOperationException("Range iteration requires a step value.");
        var element = iteration.ElementType.UnwrapLiteralType() ?? iteration.ElementType;
        var clr = scope.ResolveClrType(element);
        var current = EmitBound(scope, clr, start);
        var last = EmitBound(scope, clr, limit);
        var step = EmitBound(scope, clr, stride);
        var il = scope.ILGenerator;
        var positive = il.DefineLabel();
        var negative = il.DefineLabel();
        var body = il.DefineLabel();
        var kind = element.SpecialType;
        il.MarkLabel(begin);
        EmitStepTest(il, kind, step, positive, greater: true);
        EmitStepTest(il, kind, step, negative, greater: false);
        il.Emit(OpCodes.Br, end);
        il.MarkLabel(positive);
        EmitRangeExit(il, kind, current, last, end, true, iteration.RangeUpperExclusive);
        il.Emit(OpCodes.Br, body);
        il.MarkLabel(negative);
        EmitRangeExit(il, kind, current, last, end, false, iteration.RangeUpperExclusive);
        il.MarkLabel(body);
        il.Emit(OpCodes.Ldloc, current);
        EmitElement(scope, statement.Local, element, statement.Local?.Type ?? element);
        new StatementGenerator(scope, statement.Body).Emit();
        il.MarkLabel(next);
        scope.EmitRangeLoopIncrement(element, current, step, end);
        il.Emit(OpCodes.Br, begin);
        il.MarkLabel(end);
    }

    private static void EmitStepTest(IILBuilder il, SpecialType kind, IILocal step, ILLabel target, bool greater)
    {
        il.Emit(OpCodes.Ldloc, step);
        switch (kind)
        {
            case SpecialType.System_Decimal:
                il.Emit(OpCodes.Ldsfld, DecimalMembers.Zero);
                il.Emit(OpCodes.Call, DecimalMembers.Compare);
                il.Emit(OpCodes.Ldc_I4_0);
                break;
            case SpecialType.System_Int64 or SpecialType.System_UInt64:
                il.Emit(OpCodes.Ldc_I8, 0L);
                break;
            case SpecialType.System_Single:
                il.Emit(OpCodes.Ldc_R4, 0f);
                break;
            case SpecialType.System_Double:
                il.Emit(OpCodes.Ldc_R8, 0d);
                break;
            default:
                il.Emit(OpCodes.Ldc_I4_0);
                break;
        }

        if (IsUnsigned(kind))
            il.Emit(greater ? OpCodes.Bgt_Un : OpCodes.Blt_Un, target);
        else
            il.Emit(greater ? OpCodes.Bgt : OpCodes.Blt, target);
    }

    internal static void EmitRangeExit(IILBuilder il, SpecialType kind, IILocal current, IILocal last, ILLabel end,
        bool positive, bool upperExclusive)
    {
        il.Emit(OpCodes.Ldloc, current);
        il.Emit(OpCodes.Ldloc, last);
        if (kind == SpecialType.System_Decimal)
        {
            il.Emit(OpCodes.Call, DecimalMembers.Compare);
            il.Emit(OpCodes.Ldc_I4_0);
        }

        if (IsUnsigned(kind))
        {
            if (positive)
                il.Emit(upperExclusive ? OpCodes.Bge_Un : OpCodes.Bgt_Un, end);
            else
                il.Emit(upperExclusive ? OpCodes.Ble_Un : OpCodes.Blt_Un, end);
        }
        else if (positive)
            il.Emit(upperExclusive ? OpCodes.Bge : OpCodes.Bgt, end);
        else
            il.Emit(upperExclusive ? OpCodes.Ble : OpCodes.Blt, end);
    }

    private static bool IsUnsigned(SpecialType kind) => kind is SpecialType.System_Byte or SpecialType.System_UInt16 or
        SpecialType.System_Char or SpecialType.System_UInt32 or SpecialType.System_UInt64;

    private static class DecimalMembers
    {
        internal static readonly FieldInfo Zero = typeof(decimal).GetField(nameof(decimal.Zero))!;
        internal static readonly MethodInfo Compare = typeof(decimal).GetMethod(nameof(decimal.Compare), [typeof(decimal), typeof(decimal)])!;
    }

    private static void EmitEnumerator(Scope scope, BoundForStatement statement, ILLabel begin, ILLabel next, ILLabel end,
        ImmutableArray<LabelSymbol> labels)
    {
        var iteration = statement.Iteration;
        var factory = iteration.GetEnumeratorMethod ?? throw new InvalidOperationException("Missing GetEnumerator method.");
        var advance = iteration.MoveNextMethod ?? throw new InvalidOperationException("Missing MoveNext method.");
        var getter = iteration.CurrentGetter ?? throw new InvalidOperationException("Missing Current getter.");
        var collection = statement.Collection;
        var invocation = factory.IsExtensionMethod
            ? new BoundInvocationExpression(factory, [collection])
            : new BoundInvocationExpression(factory, [], collection);
        new ExpressionGenerator(scope, collection).EmitInvocationExpressionBase(invocation);

        var il = scope.ILGenerator;
        var type = factory.ReturnType;
        var clr = scope.ResolveClrType(type);
        var cursor = il.DeclareLocal(clr);
        il.Emit(OpCodes.Stloc, cursor);

        // A failed acquisition must never dispose an uninitialized enumerator.
        var compilation = scope.Compilation;
        var contract = compilation.Options.RuntimeDisposalContract;
        MethodSymbol? dispose = null;
        var runtimeCheck = false;
        if (contract is not { UseExceptionHandling: false })
        {
            UseDisposalUtilities.TryResolveUseDisposeMethod(compilation, type, false, out dispose, out _);
            if (dispose is null && contract is null && !type.IsValueType &&
                type is not NamedTypeSymbol { IsClosed: true } &&
                compilation.GetTypeByMetadataName("System.IDisposable") is { } disposable)
            {
                runtimeCheck = UseDisposalUtilities.TryResolveUseDisposeMethod(compilation, disposable, false, out dispose, out _);
            }
        }

        var loop = scope;
        var exhausted = end;
        if (dispose is not null)
        {
            il.BeginExceptionBlock();
            loop = new Scope(scope);
            loop.EnterExceptionRegion(scope.MethodBodyGenerator.GetOrCreateReturnLabel());
            exhausted = il.DefineLabel();
            loop.SetLoopTargets(exhausted, next, labels);
        }

        il.MarkLabel(begin);
        EmitCall(scope, cursor, type, advance);
        il.Emit(OpCodes.Brfalse, exhausted);
        EmitCall(scope, cursor, type, getter);
        EmitElement(scope, statement.Local, getter.ReturnType, statement.Local?.Type ?? iteration.ElementType);
        new StatementGenerator(loop, statement.Body).Emit();
        il.MarkLabel(next);
        il.Emit(OpCodes.Br, begin);

        if (dispose is not null)
        {
            il.MarkLabel(exhausted);
            il.BeginFinallyBlock();
            var method = scope.GetMethodInfo(dispose);
            if (type.IsValueType)
            {
                il.Emit(OpCodes.Ldloca, cursor);
                il.Emit(OpCodes.Constrained, clr);
                il.Emit(OpCodes.Callvirt, method);
            }
            else
            {
                var resource = cursor;
                if (runtimeCheck)
                {
                    var owner = scope.ResolveClrType(dispose.ContainingType!);
                    resource = il.DeclareLocal(owner);
                    il.Emit(OpCodes.Ldloc, cursor);
                    il.Emit(OpCodes.Isinst, owner);
                    il.Emit(OpCodes.Stloc, resource);
                }

                var skip = il.DefineLabel();
                il.Emit(OpCodes.Ldloc, resource);
                il.Emit(OpCodes.Brfalse, skip);
                il.Emit(OpCodes.Ldloc, resource);
                il.Emit(OpCodes.Callvirt, method);
                il.MarkLabel(skip);
            }
            il.EndExceptionBlock();
        }
        il.MarkLabel(end);
    }

    private static void EmitCall(Scope scope, IILocal cursor, TypeSymbol type, MethodSymbol method)
    {
        var il = scope.ILGenerator;
        var virtualCall = !type.IsValueType && (method.IsVirtual || method.ContainingType?.TypeKind == TypeKind.Interface);
        il.Emit(type.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, cursor);
        il.Emit(virtualCall ? OpCodes.Callvirt : OpCodes.Call, scope.GetMethodInfo(method));
    }
}
