using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class DeconstructPatternEmission
{
    internal static void Match(ExpressionGenerator host, BoundDeconstructPattern pattern, TypeSymbol input,
        Generator scope, ILLabel? failure)
    {
        var il = host.ILGenerator;
        var failed = failure ?? il.DefineLabel();
        var type = pattern.NarrowedType ?? input.GetNonNullableType();
        var preserve = !pattern.DeconstructMethod.IsExtensionMethod && pattern.Designator is not null and not BoundDiscardDesignator;
        var receiver = PatternReceiverEmission.Prepare(host, input, type, failed, preserve, out var capture);
        Invoke(host, pattern, receiver, type, scope, failed);
        PatternCaptureEmission.FromLocal(host, pattern.Designator, capture, scope);
        if (failure is not null)
            return;

        var done = il.DefineLabel();
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(failed);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
    }

    internal static void Assign(ExpressionGenerator host, BoundDeconstructPattern pattern, IILocal source, TypeSymbol input)
    {
        var type = pattern.ReceiverType;
        var conversion = host.Compilation.ClassifyConversion(input, type);
        if (!conversion.Exists)
            return;

        var il = host.ILGenerator;
        var receiver = il.DeclareLocal(host.ResolveClrType(type));
        il.Emit(OpCodes.Ldloc, source);
        host.EmitConversion(input, type, conversion);
        il.Emit(OpCodes.Stloc, receiver);
        Invoke(host, pattern, receiver, type, host, null);
    }

    private static void Invoke(ExpressionGenerator host, BoundDeconstructPattern pattern, IILocal receiver,
        TypeSymbol type, Generator scope, ILLabel? failed)
    {
        var il = host.ILGenerator;
        var method = pattern.DeconstructMethod;
        var parameters = method.Parameters;
        var extension = method.IsExtensionMethod;
        var offset = extension ? 1 : 0;
        var outputs = new IILocal[parameters.Length - offset];
        var address = !extension && ExpressionGenerator.RequiresValueTypeHandling(type);
        il.Emit(address ? OpCodes.Ldloca : OpCodes.Ldloc, receiver);
        if (extension && !SymbolEqualityComparer.Default.Equals(type, pattern.ReceiverType))
            host.EmitConversion(type, pattern.ReceiverType, host.Compilation.ClassifyConversion(type, pattern.ReceiverType));

        for (var i = 0; i < outputs.Length; i++)
        {
            var output = il.DeclareLocal(host.ResolveClrType(parameters[i + offset].Type));
            outputs[i] = output;
            il.Emit(OpCodes.Ldloca, output);
        }

        var constrained = address && !pattern.ReceiverType.IsValueType;
        if (constrained)
            il.Emit(OpCodes.Constrained, host.ResolveClrType(type));
        il.Emit(extension || (address && !constrained) ? OpCodes.Call : OpCodes.Callvirt, host.GetMethodInfo(method));

        for (var i = 0; i < outputs.Length; i++)
        {
            var argument = pattern.Arguments[i];
            if (argument is BoundDiscardPattern)
                continue;

            var outputType = parameters[i + offset].Type;
            if (failed is ILLabel failure)
            {
                il.Emit(OpCodes.Ldloc, outputs[i]);
                host.EmitPatternTestBranchFalse(argument, outputType, scope, failure);
            }
            else
            {
                host.EmitPatternAssignment(argument, outputs[i], outputType);
            }
        }
    }
}
