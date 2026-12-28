using System;
using System.Reflection.Emit;

using static Raven.CodeAnalysis.CodeGen.ValueConversionEmission;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ConditionalValueEmission
{
    internal static void BranchFalse(Scope scope, BoundExpression condition, ILLabel target)
    {
        while (condition is BoundParenthesizedExpression parenthesized)
            condition = parenthesized.Expression;

        switch (condition)
        {
            case BoundLiteralExpression { Kind: BoundLiteralExpressionKind.TrueLiteral }:
                return;
            case BoundLiteralExpression { Kind: BoundLiteralExpressionKind.FalseLiteral }:
                scope.ILGenerator.Emit(OpCodes.Br, target);
                return;
            default:
                // Ordinary expression emission owns short-circuiting and operator semantics.
                new ExpressionGenerator(scope, condition).Emit();
                scope.ILGenerator.Emit(OpCodes.Brfalse, target);
                return;
        }
    }

    internal static void Choose(ExpressionGenerator host, BoundIfExpression node)
    {
        var il = host.ILGenerator;
        var otherwise = il.DefineLabel();
        // Pattern bindings in the condition belong to the successful arm.
        var scope = new Scope(host);
        BranchFalse(scope, node.Condition, otherwise);

        var type = node.Type is { } resultType ? host.ResolveClrType(resultType) : null;
        // A stack join can erase the selected interface to object.
        var result = node.ElseBranch is not null && type is { IsInterface: true }
            ? il.DeclareLocal(type)
            : null;

        Arm(scope, node.ThenBranch, type, result);
        if (node.ElseBranch is not { } alternative)
        {
            il.MarkLabel(otherwise);
            return;
        }

        var end = il.DefineLabel();
        il.Emit(OpCodes.Br, end);
        il.MarkLabel(otherwise);
        Arm(new Scope(host), alternative, type, result);
        il.MarkLabel(end);
        if (result is not null)
            il.Emit(OpCodes.Ldloc, result);
    }

    private static void Arm(Scope scope, BoundExpression branch, Type? type, IILocal? result)
    {
        new ExpressionGenerator(scope, branch).Emit();
        if (result is not null && BoundNodeFacts.IsAbruptExpression(branch))
            return;

        if (type is { IsValueType: false } && branch.Type is { IsValueType: true } valueType)
            scope.ILGenerator.Emit(OpCodes.Box, scope.ResolveClrType(valueType));

        if (result is not null)
            scope.ILGenerator.Emit(OpCodes.Stloc, result);
    }

    internal static void Coalesce(ExpressionGenerator host, BoundNullCoalesceExpression node)
    {
        var il = host.ILGenerator;
        var leftType = node.Left.Type ?? node.Type;
        var leftClrType = host.ResolveClrType(leftType);
        var resultClrType = host.ResolveClrType(node.Type);

        if (leftClrType.IsValueType && leftClrType.IsGenericType && leftClrType.GetGenericTypeDefinition() == typeof(Nullable<>))
        {
            var leftLocal = il.DeclareLocal(leftClrType);
            host.EmitExpression(node.Left);
            il.Emit(OpCodes.Stloc, leftLocal);

            var loadRight = il.DefineLabel();
            var end = il.DefineLabel();

            il.Emit(OpCodes.Ldloca, leftLocal);
            var hasValueGetter = GetNullableHasValueGetter(leftClrType);
            il.Emit(OpCodes.Call, hasValueGetter);
            il.Emit(OpCodes.Brfalse, loadRight);

            // Reflection.Emit can construct distinct Type objects for the same
            // Nullable<T> when T is still being built in this compilation.
            if (leftClrType == resultClrType ||
                (resultClrType.IsGenericType && resultClrType.GetGenericTypeDefinition() == typeof(Nullable<>) &&
                 SymbolEqualityComparer.Default.Equals(leftType, node.Type)))
            {
                // Both branches must leave a Nullable<T> on the stack.
                il.Emit(OpCodes.Ldloc, leftLocal);
            }
            else
            {
                il.Emit(OpCodes.Ldloca, leftLocal);
                il.Emit(OpCodes.Call, GetNullableValueGetter(leftClrType));
                if (!resultClrType.IsValueType)
                    il.Emit(OpCodes.Box, leftClrType.GenericTypeArguments[0]);
            }

            il.Emit(OpCodes.Br, end);

            il.MarkLabel(loadRight);
            host.EmitExpression(node.Right);

            il.MarkLabel(end);
            return;
        }

        // An interface result needs a typed join: distinct operand interfaces may
        // share several bases, so the verifier's stack merge can choose another one.
        if (resultClrType.IsInterface)
        {
            var result = il.DeclareLocal(resultClrType);
            var end = il.DefineLabel();
            host.EmitExpression(node.Left);
            il.Emit(OpCodes.Stloc, result);
            il.Emit(OpCodes.Ldloc, result);
            il.Emit(OpCodes.Brtrue, end);
            host.EmitExpression(node.Right);
            if (!BoundNodeFacts.IsAbruptExpression(node.Right))
                il.Emit(OpCodes.Stloc, result);
            il.MarkLabel(end);
            il.Emit(OpCodes.Ldloc, result);
            return;
        }

        host.EmitExpression(node.Left);

        var endLabel = il.DefineLabel();

        // Keep T for the result. The null test needs an object reference
        // even when a class constraint guarantees that T is a reference.
        il.Emit(OpCodes.Dup);
        if (leftClrType.IsGenericParameter)
            il.Emit(OpCodes.Box, leftClrType);
        il.Emit(OpCodes.Brtrue, endLabel);

        il.Emit(OpCodes.Pop);
        host.EmitExpression(node.Right);

        il.MarkLabel(endLabel);
    }
}
