using System;
using System.Collections.Immutable;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class VariableAccessEmission
{
    internal static EmitInfo EmitLocal(Generator host, LocalSymbol local, bool address = false)
    {
        if (!address && SubmissionCodeGenerator.TryEmitVariableLoad(host, local, out var submission))
            return submission;

        if (TryLoadCapture(host, local, address))
            return address ? EmitInfo.ForAddress(local, wasCaptured: true) : EmitInfo.ForValue(local, wasCaptured: true);

        var slot = host.GetLocal(local) ?? throw new InvalidOperationException($"Missing local builder for '{local.Name}'");
        host.ILGenerator.Emit(address ? OpCodes.Ldloca : OpCodes.Ldloc, slot);
        return address ? EmitInfo.ForAddress(local, slot) : EmitInfo.ForValue(local, slot);
    }

    internal static bool TryLoadCapture(Generator host, Symbol? symbol, bool address = false)
    {
        var body = host.MethodBodyGenerator;
        if (symbol is null || body.GetCapturedField(symbol) is not { } capture)
            return false;

        body.EmitLoadCaptureOwner(capture);
        host.ILGenerator.Emit(address ? OpCodes.Ldflda : OpCodes.Ldfld, capture.Field);
        return true;
    }

    internal static void EmitSelf(Generator host, BoundSelfExpression expression)
    {
        // Constructors must initialize readonly storage through their own receiver.
        var method = host.MethodSymbol;
        if (method.MethodKind != MethodKind.Constructor && TryLoadCapture(host, expression.Symbol ?? expression.Type))
            return;

        EmitReceiverValue(host.MethodBodyGenerator, expression.Type!);
    }

    internal static void EmitReceiverValue(MethodBodyGenerator host, TypeSymbol type)
    {
        var method = host.MethodSymbol;
        host.ILGenerator.Emit(OpCodes.Ldarg_0);
        if (!method.IsStatic && method.ContainingType?.IsValueType == true)
            host.ILGenerator.Emit(OpCodes.Ldobj, Generator.InstantiateType(host.ResolveClrType(type)));
    }

    internal static EmitInfo EmitParameter(Generator host, ParameterSymbol parameter)
    {
        if (TryLoadCapture(host, parameter))
            return EmitInfo.ForValue(parameter, wasCaptured: true);

        if (host.MethodBodyGenerator.LambdaClosure is { } closure && !DeclaresParameter(host.MethodSymbol, parameter))
        {
            closure.EnsureFields(ImmutableArray.Create<Symbol>(parameter));
            if (TryLoadCapture(host, parameter))
                return EmitInfo.ForValue(parameter, wasCaptured: true);
        }

        host.ILGenerator.Emit(OpCodes.Ldarg, ArgumentIndex(host, parameter));
        if (parameter.IsByRefParameter)
            IndirectAccessEmission.Load(host, parameter.GetByRefElementType());
        return EmitInfo.ForValue(parameter);
    }

    internal static void EmitParameterAddress(Generator host, ParameterSymbol parameter)
    {
        if (TryLoadCapture(host, parameter, address: true))
            return;

        // A by-ref argument already holds a managed pointer.
        host.ILGenerator.Emit(parameter.IsByRefParameter ? OpCodes.Ldarg : OpCodes.Ldarga, ArgumentIndex(host, parameter));
    }

    internal static int ArgumentIndex(Generator host, ParameterSymbol parameter) =>
        host.MethodGenerator.GetParameterBuilder(parameter).Position - (host.MethodSymbol.IsStatic ? 1 : 0);

    private static bool Matches(ParameterSymbol candidate, ParameterSymbol parameter) =>
        SymbolEqualityComparer.Default.Equals(candidate, parameter) || candidate.Name == parameter.Name;

    private static bool DeclaresParameter(MethodSymbol method, ParameterSymbol parameter)
    {
        foreach (var candidate in method.Parameters)
            if (Matches(candidate, parameter))
                return true;

        return false;
    }

    private static ParameterSymbol? UniqueParameter(MethodSymbol method, ParameterSymbol parameter)
    {
        ParameterSymbol? result = null;
        foreach (var candidate in method.Parameters)
        {
            if (!Matches(candidate, parameter))
                continue;
            if (result is not null)
                return null;
            result = candidate;
        }
        return result;
    }

    internal static void EmitCapturedValue(Generator host, Symbol symbol)
    {
        if (TryLoadCapture(host, symbol))
            return;

        var il = host.ILGenerator;
        switch (symbol)
        {
            case LocalSymbol local:
                var slot = host.GetLocal(local)
                    ?? throw new InvalidOperationException($"Missing local builder for captured local '{local.Name}'.");
                il.Emit(OpCodes.Ldloc, slot);
                break;
            case ParameterSymbol parameter:
                if (UniqueParameter(host.MethodSymbol, parameter) is { } declared)
                    il.Emit(OpCodes.Ldarg, ArgumentIndex(host, declared));
                else
                    il.Emit(host.MethodSymbol.IsStatic ? OpCodes.Ldnull : OpCodes.Ldarg_0);
                break;
            case TypeSymbol receiver:
                if (host.MethodSymbol.IsStatic)
                    throw new InvalidOperationException("Cannot capture 'self' in a static context.");
                EmitReceiverValue(host.MethodBodyGenerator, receiver);
                break;
            default:
                throw new NotSupportedException($"Capturing symbol '{symbol}' is not supported.");
        }
    }
}
