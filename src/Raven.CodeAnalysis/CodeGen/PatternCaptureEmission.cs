using System;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PatternCaptureEmission
{
    internal static void FromStack(Generator host, BoundDesignator designator, Generator scope)
        => Store(host, designator, null, scope);

    internal static void FromLocal(Generator host, BoundDesignator? designator, IILocal source, Generator scope)
        => Store(host, designator, source, scope);

    private static void Store(Generator host, BoundDesignator? designator, IILocal? source, Generator scope)
    {
        if (designator is null or BoundDiscardDesignator)
        {
            if (source is null)
                host.ILGenerator.Emit(OpCodes.Pop);
            return;
        }

        if (designator is not BoundSingleVariableDesignator single)
            throw new InvalidOperationException($"Unexpected bound designation type '{designator.GetType().Name}'.");

        var symbol = single.Local;
        var body = host.MethodBodyGenerator;
        var il = host.ILGenerator;
        if (body.GetCapturedField(symbol) is { } capture)
        {
            if (source is null)
            {
                source = il.DeclareLocal(host.ResolveClrType(symbol.Type));
                il.Emit(OpCodes.Stloc, source);
            }
            body.EmitLoadCaptureOwner(capture);
            il.Emit(OpCodes.Ldloc, source);
            il.Emit(OpCodes.Stfld, capture.Field);
            return;
        }

        var target = scope.GetLocal(symbol);
        if (target is null)
        {
            target = il.DeclareLocal(host.ResolveClrType(symbol.Type));
            target.SetLocalSymInfo(symbol.Name);
            scope.AddLocal(symbol, target);
        }

        if (source is not null)
            il.Emit(OpCodes.Ldloc, source);
        il.Emit(OpCodes.Stloc, target);
    }
}
