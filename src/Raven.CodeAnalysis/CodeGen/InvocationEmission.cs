using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class InvocationEmission
{
    internal static void Emit(ExpressionGenerator host, BoundInvocationExpression invocation, bool receiverAlreadyLoaded, bool preserveResult)
    {
        EmitCall(host, invocation, receiverAlreadyLoaded);

        if (invocation.Type.IsNever())
        {
            // The CLR does not enforce DoesNotReturn on foreign implementations.
            host.EmitUnexpectedNeverReturn();
        }
        else if (InvocationFacts.ReturnsGenericUnit(host.Compilation, invocation))
        {
            if (!preserveResult)
                host.ILGenerator.Emit(OpCodes.Pop);
        }
        else if (preserveResult && invocation.Type?.SpecialType == SpecialType.System_Unit)
        {
            host.EmitUnitValue();
        }
    }

    internal static void EmitCall(ExpressionGenerator host, BoundInvocationExpression invocation, bool receiverAlreadyLoaded)
    {
        var target = InvocationFacts.Target(invocation);
        var parameters = target.Parameters;
        if (target.IsStatic && target.IsExtensionMethod && parameters.Length > 0)
        {
            InvocationArgumentEmission.EmitExtension(host, invocation, target, parameters, receiverAlreadyLoaded);
            return;
        }

        var receiver = invocation.Receiver;
        var receiverType = receiver?.Type.UnwrapLiteralType();
        if (target is SourceLambdaSymbol { IsStatic: false } &&
            (receiver is BoundSelfExpression or BoundBaseExpression ||
             receiverType is not null && target.ContainingType is { } owner &&
             !SymbolEqualityComparer.Default.Equals(receiverType, owner)))
        {
            receiver = null;
            receiverType = null;
        }

        var closure = MethodGroupEmission.GetClosure(host, target);
        if (closure is not null)
            LambdaEmission.EmitClosure(host, closure, closure.GetRuntimeType(host.MethodGenerator.TypeGenerator.CodeGen));

        var constrained = InvocationFacts.RequiresConstrainedCall(target, receiverType);
        if (!target.IsStatic)
            EmitReceiver(host, receiver, receiverType, target.ContainingType, receiverAlreadyLoaded,
                invocation.RequiresReceiverAddress || constrained, constrained);

        InvocationArgumentEmission.EmitOrdinary(host, invocation, target, parameters, receiver);
        Dispatch(host, target, closure, receiver, receiverType, constrained);
    }

    private static void EmitReceiver(ExpressionGenerator host, BoundExpression? receiver, TypeSymbol? type,
        TypeSymbol? owner, bool loaded, bool needsAddress, bool constrained)
    {
        var il = host.ILGenerator;
        var addressLoaded = loaded && needsAddress;
        if (!loaded)
        {
            addressLoaded = (needsAddress || owner?.IsValueType == true) &&
                TryLoadAddress(host, receiver, type, owner, constrained);
            if (!addressLoaded)
            {
                if (receiver is null)
                    il.Emit(OpCodes.Ldarg_0);
                else
                    host.EmitRequiredValue(receiver);
            }
        }

        if ((loaded || addressLoaded) && type is NullableTypeSymbol nullable &&
            nullable.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType &&
            owner?.SpecialType != SpecialType.System_Nullable_T)
            type = nullable.UnderlyingType;

        if (type is null || (!constrained && !type.IsValueType))
            return;

        if (!constrained && !InvocationFacts.CanUseReceiverAddress(type, owner))
        {
            il.Emit(OpCodes.Box, Generator.InstantiateType(host.ResolveClrType(type)));
        }
        else if (!addressLoaded)
        {
            var temporary = il.DeclareLocal(Generator.InstantiateType(host.ResolveClrType(type)));
            il.Emit(OpCodes.Stloc, temporary);
            il.Emit(OpCodes.Ldloca, temporary);
        }
    }

    private static bool TryLoadAddress(ExpressionGenerator host, BoundExpression? receiver, TypeSymbol? type,
        TypeSymbol? owner, bool constrained)
    {
        // An interface constraint alone does not tell us whether T is a struct.
        // Mutations must reach the original storage, even for an open T.
        if (constrained && type is TypeParameterSymbol)
        {
            if (receiver is BoundArrayAccessExpression element)
            {
                ArrayAccessEmission.Address(host, element, constrainedReceiver: true);
                return true;
            }

            if (receiver is BoundLocalAccess or BoundFieldAccess or BoundMemberAccessExpression { Member: FieldSymbol }
                or BoundParameterAccess { Parameter.RefKind: RefKind.None or RefKind.Ref or RefKind.Out })
                return ReceiverAddressEmission.TryEmit(host, receiver);
        }

        return ReceiverAddressEmission.TryEmitValue(host, receiver, receiver?.Type, owner);
    }

    private static void Dispatch(ExpressionGenerator host, MethodSymbol target, LambdaClosure? closure,
        BoundExpression? receiver, TypeSymbol? receiverType, bool constrained)
    {
        var method = MethodGroupEmission.GetCallableMethod(host, target, closure);
        var il = host.ILGenerator;
        if (target.IsStatic)
        {
            if (target.IsAbstract && target.ContainingType?.TypeKind == TypeKind.Interface &&
                receiverType is TypeParameterSymbol parameter)
                il.Emit(OpCodes.Constrained, host.ResolveClrType(parameter));

            il.Emit(OpCodes.Call, method);
        }
        else if (constrained && receiverType is not null)
        {
            il.Emit(OpCodes.Constrained, host.ResolveClrType(receiverType));
            il.Emit(OpCodes.Callvirt, method);
        }
        else
        {
            var baseCall = BoundReceiverFacts.IsBaseReceiver(receiver);
            if (baseCall)
                method = host.ResolveBaseCall(target, method);

            il.Emit(baseCall || target.ContainingType?.IsValueType == true ? OpCodes.Call : OpCodes.Callvirt, method);
        }
    }
}
