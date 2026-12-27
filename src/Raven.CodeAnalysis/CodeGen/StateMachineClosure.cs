using System;
using System.Collections.Generic;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal static class StateMachineClosure
{
    internal static BoundBlockStatement Emit(MethodBodyGenerator host, TypeGenerator.LambdaClosure closure,
        Type closureType, IILocal storage, HashSet<Symbol> captures, BoundBlockStatement body,
        NamedTypeSymbol machine)
    {
        var il = host.ILGenerator;
        var resolver = host.MethodGenerator.TypeGenerator.CodeGen.RuntimeSymbolResolver;
        var isDefinition = closureType == closure.TypeBuilder;
        var constructor = isDefinition
            ? closure.Constructor
            : TypeBuilder.GetConstructor(closureType, closure.Constructor);
        var closureField = host.TypeBuilder.DefineField("<>sharedClosure", closureType, FieldAttributes.Private);

        // MoveNext must reuse the same closure even when the builder copies the state machine.
        il.Emit(OpCodes.Ldarg_0);
        il.Emit(OpCodes.Ldfld, closureField);
        il.Emit(OpCodes.Stloc, storage);
        var initialized = il.DefineLabel();
        il.Emit(OpCodes.Ldloc, storage);
        il.Emit(OpCodes.Brtrue, initialized);
        il.Emit(OpCodes.Newobj, constructor);
        il.Emit(OpCodes.Stloc, storage);
        il.Emit(OpCodes.Ldarg_0);
        il.Emit(OpCodes.Ldloc, storage);
        il.Emit(OpCodes.Stfld, closureField);

        Dictionary<FieldSymbol, LocalSymbol>? locals = null;
        foreach (var captured in captures)
        {
            if (captured is LocalSymbol local)
            {
                if (ClosureStorage.GetStorage(machine, local) is { } field)
                {
                    locals ??= new(SymbolEqualityComparer.Default);
                    locals.Add(field, local);
                }
                continue;
            }

            if (!closure.TryGetField(captured, out var target))
                continue;

            var source = ClosureStorage.GetStorage(machine, captured);
            if (source is null)
                throw new InvalidOperationException($"No state-machine storage for captured symbol '{captured}'.");

            il.Emit(OpCodes.Ldloc, storage);
            il.Emit(OpCodes.Ldarg_0);
            il.Emit(OpCodes.Ldfld, resolver.GetFieldInfo(source));
            il.Emit(OpCodes.Stfld, isDefinition
                ? target
                : TypeBuilder.GetField(closureType, target));
        }
        il.MarkLabel(initialized);

        // State-machine lowering selected suspension storage before emission planned the
        // shared closure. Redirect those accesses to the original local symbol so
        // the normal capture emitter uses the same field as every callback.
        return locals is null ? body : (BoundBlockStatement)new StateMachineCapturedLocalRewriter(locals).VisitBlockStatement(body)!;
    }

    private sealed class StateMachineCapturedLocalRewriter(Dictionary<FieldSymbol, LocalSymbol> locals) : BoundTreeRewriter
    {
        public override BoundExpression? VisitExpression(BoundExpression? node)
            => node is BoundFunctionExpression ? node : base.VisitExpression(node);

        public override BoundNode? VisitFunctionStatement(BoundFunctionStatement node) => node;

        public override BoundNode? VisitFieldAccess(BoundFieldAccess node)
            => locals.TryGetValue(node.Field, out var local)
                ? new BoundLocalAccess(local, node.Reason)
                : base.VisitFieldAccess(node);

        public override BoundNode? VisitMemberAccessExpression(BoundMemberAccessExpression node)
            => node.Member is FieldSymbol field && locals.TryGetValue(field, out var local)
                ? new BoundLocalAccess(local, node.Reason)
                : base.VisitMemberAccessExpression(node);

        public override BoundNode? VisitFieldAssignmentExpression(BoundFieldAssignmentExpression node)
            => locals.TryGetValue(node.Field, out var local)
                ? new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local),
                    VisitExpression(node.Right)!, node.UnitType)
                : base.VisitFieldAssignmentExpression(node);

        public override BoundNode? VisitAddressOfExpression(BoundAddressOfExpression node)
            => node.Symbol is FieldSymbol field && locals.TryGetValue(field, out var local)
                ? new BoundAddressOfExpression(new BoundLocalAccess(local))
                : base.VisitAddressOfExpression(node);
    }
}
