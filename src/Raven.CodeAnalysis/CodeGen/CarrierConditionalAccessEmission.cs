using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal readonly struct CarrierConditionalAccessEmission(ExpressionGenerator host,
    BoundCarrierConditionalAccessExpression access, Type owner, IILocal receiver)
{
    internal static void Emit(ExpressionGenerator host, BoundCarrierConditionalAccessExpression access)
    {
        if (access.CarrierKind is not (BoundCarrierKind.Optional or BoundCarrierKind.Result))
            throw new NotSupportedException();

        var runtimeType = Generator.InstantiateType(host.ResolveClrType(access.Receiver.Type!));
        var info = new ExpressionGenerator(host, access.Receiver).Emit2();
        var storage = StatementValueEmission.Spill(host, runtimeType, info);
        new CarrierConditionalAccessEmission(host, access, runtimeType, storage).EmitBranches();
    }

    private void EmitBranches()
    {
        var il = host.ILGenerator;
        var present = il.DefineLabel();
        var done = il.DefineLabel();
        var probe = access.ResultTryGetValueForOkCaseMethod ?? access.OptionTryGetValueMethod
            ?? throw new InvalidOperationException("Missing conditional carrier extractor.");
        var output = Extract(probe, present, out var outputType);

        if (access.CarrierKind == BoundCarrierKind.Result)
            EmitFailure();
        else
            Wrap(access.OptionNoneCtorOrFactory);
        il.Emit(OpCodes.Br, done);

        il.MarkLabel(present);
        var payloadType = Generator.InstantiateType(host.ResolveClrType(access.PayloadType));
        var payload = output;
        if (outputType != payloadType)
        {
            Read(output, outputType, access.ReceiverResultOkValueGetter ?? access.OptionSomeValueGetter);
            payload = il.DeclareLocal(payloadType);
            il.Emit(OpCodes.Stloc, payload);
        }

        var scope = new Scope(host);
        scope.AddLocal(access.PayloadLocal, payload);
        new ExpressionGenerator(scope, access.WhenPresent, EmitContext.Value).Emit2();
        // A continuation returning the mapped carrier already supplies the result.
        if (!SymbolEqualityComparer.Default.Equals(access.WhenPresent.Type, access.ResultType))
            Wrap(access.ResultOkCtor ?? access.OptionSomeCtor);
        il.MarkLabel(done);
    }

    private IILocal Extract(MethodSymbol probe, ILLabel present, out Type outputType)
    {
        var il = host.ILGenerator;
        var method = host.GetMethodInfo(probe);
        // Close nested cases over the input carrier, even when the member changes the payload type.
        outputType = RuntimeCarrierProjection.TryGetOutLocalElementType(method, owner)
            ?? Generator.InstantiateType(host.ResolveClrType(probe.Parameters[0].GetByRefElementType()));
        var output = il.DeclareLocal(outputType);
        il.Emit(owner.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, receiver);
        il.Emit(OpCodes.Ldloca, output);
        il.Emit(owner.IsValueType ? OpCodes.Call : OpCodes.Callvirt, method);
        il.Emit(OpCodes.Brtrue, present);
        return output;
    }

    private void Read(IILocal output, Type type, MethodSymbol? getter)
    {
        if (getter is null)
            throw new InvalidOperationException("Missing conditional carrier payload getter.");
        var il = host.ILGenerator;
        il.Emit(type.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, output);
        il.Emit(type.IsValueType ? OpCodes.Call : OpCodes.Callvirt, host.GetMethodInfo(getter));
    }

    private void EmitFailure()
    {
        var constructor = access.ResultErrorCtor
            ?? throw new InvalidOperationException("Missing failure constructor.");
        if (constructor.Parameters.Length != 0)
        {
            var il = host.ILGenerator;
            var target = constructor.Parameters[0].Type;
            var probe = access.ResultTryGetValueForErrorCaseMethod
                ?? throw new InvalidOperationException("Missing failure extractor.");
            var getter = access.ReceiverResultErrorDataGetter
                ?? throw new InvalidOperationException("Missing failure payload getter.");
            var found = il.DefineLabel();
            var ready = il.DefineLabel();
            var output = Extract(probe, found, out var type);
            host.EmitDefaultValue(target);
            il.Emit(OpCodes.Br, ready);

            il.MarkLabel(found);
            Read(output, type, getter);
            if (!SymbolEqualityComparer.Default.Equals(getter.ReturnType, target))
            {
                var conversion = host.Compilation.ClassifyConversion(getter.ReturnType, target);
                if (conversion.Exists && !conversion.IsIdentity)
                    host.EmitConversion(getter.ReturnType, target, conversion);
                else if (!conversion.Exists)
                {
                    var destination = Generator.InstantiateType(host.ResolveClrType(target));
                    il.Emit(destination.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, destination);
                }
            }
            il.MarkLabel(ready);
        }
        Wrap(constructor);
    }

    private void Wrap(MethodSymbol? constructor)
    {
        if (constructor?.ContainingType is not { } variant || access.ResultType is not NamedTypeSymbol carrier ||
            !carrier.TryGetUnionCarrierConstructor(variant, out var wrapper))
            throw new InvalidOperationException("Missing conditional carrier constructor.");
        var il = host.ILGenerator;
        il.Emit(OpCodes.Newobj, host.GetConstructorInfo(constructor));
        il.Emit(OpCodes.Newobj, host.GetConstructorInfo(wrapper));
    }
}
