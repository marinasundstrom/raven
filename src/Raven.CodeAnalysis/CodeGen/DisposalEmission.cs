using System;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class DisposalEmission
{
    // Expression and statement generators can separate two lexical scopes.
    internal static Scope? FindFirst(Generator? current, Scope? stop = null)
    {
        while (current is not null && !ReferenceEquals(current, stop))
        {
            if (current is Scope { LocalsToDispose.IsEmpty: false } scope)
                return scope;
            current = current.Parent;
        }

        return null;
    }

    internal static void EmitExit(Scope? start, Scope? stop = null)
    {
        var scope = FindFirst(start, stop);
        if (scope is null || ResolveDispose(scope) is not { } dispose)
            return;

        for (; scope is not null; scope = FindFirst(scope.Parent, stop))
            EmitLocals(scope, scope.LocalsToDispose, dispose);
    }

    internal static void EmitLocals(Scope scope, ImmutableArray<LocalSymbol> locals)
    {
        if (!locals.IsDefaultOrEmpty && ResolveDispose(scope) is { } dispose)
            EmitLocals(scope, locals, dispose);
    }

    private static MethodInfo? ResolveDispose(Scope scope)
    {
        var type = scope.Compilation.GetSpecialType(SpecialType.System_IDisposable);
        if (type.TypeKind == TypeKind.Error)
            return null;

        return scope.ResolveClrType(type).GetMethod(nameof(IDisposable.Dispose), Type.EmptyTypes)
            ?? throw new InvalidOperationException("Missing IDisposable.Dispose method.");
    }

    private static void EmitLocals(Scope scope, ImmutableArray<LocalSymbol> locals, MethodInfo dispose)
    {
        var il = scope.ILGenerator;
        for (var i = locals.Length - 1; i >= 0; i--)
        {
            var local = locals[i];
            var type = local.Type;
            if (type is null or { TypeKind: TypeKind.Error } || scope.GetLocal(local) is not { } storage)
                continue;

            if (type.IsReferenceType || type.TypeKind == TypeKind.Null)
            {
                var skip = il.DefineLabel();
                il.Emit(OpCodes.Ldloc, storage);
                il.Emit(OpCodes.Brfalse, skip);
                il.Emit(OpCodes.Ldloc, storage);
                il.Emit(OpCodes.Callvirt, dispose);
                il.MarkLabel(skip);
            }
            else
            {
                il.Emit(OpCodes.Ldloca, storage);
                il.Emit(OpCodes.Constrained, scope.ResolveClrType(type));
                il.Emit(OpCodes.Callvirt, dispose);
            }
        }
    }
}
