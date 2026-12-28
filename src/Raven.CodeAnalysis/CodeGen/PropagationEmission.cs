using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// For propagation expressions that survive lowering.
internal readonly struct PropagationEmission(ExpressionGenerator host, BoundPropagateExpression node,
    Type owner, IILocal operand)
{
    private static readonly ConstructorInfo InvalidOperation = typeof(InvalidOperationException).GetConstructor([typeof(string)])!;

    internal static void Emit(ExpressionGenerator host, BoundPropagateExpression node, bool preserveResult)
    {
        var owner = host.ResolveClrType(node.Operand.Type!);
        var info = new ExpressionGenerator(host, node.Operand).Emit2();
        var operand = StatementValueEmission.Spill(host, owner, info);
        new PropagationEmission(host, node, owner, operand).EmitValue(preserveResult);
    }

    private MethodSymbol Find(TypeSymbol? variant, string name, TypeSymbol? payload)
    {
        if (node.Operand.Type?.GetNonNullableType() is NamedTypeSymbol carrier &&
            PropagationAccessors.Find(carrier, variant, name, payload) is { } accessor)
            return accessor;
        throw new InvalidOperationException($"Missing propagation accessor for '{name}' on '{node.Operand.Type}'.");
    }

    private void EmitValue(bool preserveResult)
    {
        var il = host.ILGenerator;
        var accessor = node.TryGetOutputMethod ?? Find(node.OkCaseType, node.OkCaseName, node.OkType);
        var method = RuntimeCarrierProjection.CloseMethod(owner, host.GetMethodInfo(accessor));
        var direct = node.TryGetOutputMethod is not null || node.OkCaseType is null ||
            PropagationAccessors.CarriesPayload(accessor.Parameters[0].GetByRefElementType(), node.OkType);
        var type = direct ? host.ResolveClrType(node.OkType) :
            RuntimeCarrierProjection.TryGetOutLocalElementType(method, method.DeclaringType ?? owner)
            ?? host.ResolveClrType(node.OkCaseType!);
        var success = il.DefineLabel();
        var output = Extract(method, type, success);
        EmitFailure();
        StatementValueEmission.EmitPropagationReturn(host, node.EnclosingResultType);
        il.MarkLabel(success);

        if (direct)
        {
            if (preserveResult)
                il.Emit(OpCodes.Ldloc, output);
            return;
        }

        var getter = node.OkValueProperty?.GetMethod is { } symbol ? host.GetMethodInfo(symbol) :
            type.GetProperty("Value", BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)?.GetMethod
            ?? throw new InvalidOperationException($"Missing success payload getter on '{type}'.");
        Read(type, output, getter);
        if (!preserveResult)
            il.Emit(OpCodes.Pop);
    }

    private IILocal Extract(MethodInfo method, Type type, ILLabel present)
    {
        var il = host.ILGenerator;
        var output = il.DeclareLocal(type);
        il.Emit(owner.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, operand);
        il.Emit(OpCodes.Ldloca, output);
        il.Emit(owner.IsValueType ? OpCodes.Call : OpCodes.Callvirt, method);
        il.Emit(OpCodes.Brtrue, present);
        return output;
    }

    private void Read(Type type, IILocal local, MethodInfo getter)
    {
        var il = host.ILGenerator;
        il.Emit(type.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, local);
        il.Emit(type.IsValueType ? OpCodes.Call : OpCodes.Callvirt, getter);
    }

    private void EmitFailure()
    {
        var il = host.ILGenerator;
        var factory = node.EnclosingErrorConstructor;
        if (node.TryGetOutputMethod is not null)
        {
            if (!factory.IsStatic || factory.Parameters.Length != 1 || node.TryGetResidualMethod is not { } residual)
                throw new InvalidOperationException("Missing propagation residual contract.");
            EmitPayload(residual, factory.Parameters[0].Type, true);
            il.Emit(OpCodes.Call, host.GetMethodInfo(factory));
            return;
        }

        if (factory.Parameters.Length == 1)
            EmitPayload(Find(node.ErrorCaseType, node.ErrorCaseName, null), factory.Parameters[0].Type, false);
        else if (factory.Parameters.Length != 0)
            throw new InvalidOperationException("Expected zero or one error payload.");

        il.Emit(OpCodes.Newobj, host.GetConstructorInfo(factory));
        var variant = factory.ContainingType!;
        if (SymbolEqualityComparer.Default.Equals(node.EnclosingResultType, variant))
            return;
        if (node.EnclosingResultType is not NamedTypeSymbol carrier ||
            !carrier.TryGetUnionCarrierConstructor(variant, out var constructor))
            throw new InvalidOperationException($"Missing union constructor for '{variant}'.");
        il.Emit(OpCodes.Newobj, host.GetConstructorInfo(constructor));
    }

    private void EmitPayload(MethodSymbol accessor, TypeSymbol target, bool residual)
    {
        var il = host.ILGenerator;
        var output = accessor.Parameters[0].GetByRefElementType();
        var type = host.ResolveClrType(output);
        var method = RuntimeCarrierProjection.CloseMethod(owner, host.GetMethodInfo(accessor));
        var present = il.DefineLabel();
        var local = Extract(method, type, present);
        // Match the default exception emitted by PropagationLowering for an invalid residual.
        if (residual)
            il.Emit(OpCodes.Ldnull);
        else
        {
            il.Emit(OpCodes.Ldstr, "Propagation failed to extract a failure payload.");
            il.Emit(OpCodes.Newobj, InvalidOperation);
        }
        il.Emit(OpCodes.Throw);
        il.MarkLabel(present);

        var source = residual ? output : node.ErrorType ?? host.Compilation.ErrorTypeSymbol;
        if (residual || PropagationAccessors.CarriesPayload(output, source))
            il.Emit(OpCodes.Ldloc, local);
        else
            Read(type, local, host.GetMethodInfo(Getter(output, "Value") ?? Getter(output, "Error") ??
                Getter(output, "Data") ?? throw new InvalidOperationException($"Missing error payload getter on '{output}'.")));

        var conversion = node.ErrorConversion.Exists ? node.ErrorConversion : host.Compilation.ClassifyConversion(source, target);
        if (conversion.Exists && !conversion.IsIdentity)
            host.EmitConversion(source, target, conversion);
        else if (!conversion.Exists && !residual)
        {
            var destination = host.ResolveClrType(target);
            il.Emit(destination.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, destination);
        }
    }

    private static MethodSymbol? Getter(TypeSymbol type, string name)
    {
        foreach (var member in type.GetMembers(name))
            if (member is PropertySymbol property)
                return property.GetMethod;
        return null;
    }
}
