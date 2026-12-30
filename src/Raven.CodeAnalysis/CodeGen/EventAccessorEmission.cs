using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class EventAccessorEmission
{
    private static readonly MethodInfo Combine = Resolve(nameof(Delegate.Combine));
    private static readonly MethodInfo Remove = Resolve(nameof(Delegate.Remove));

    private static MethodInfo Resolve(string name) =>
        typeof(Delegate).GetMethod(name, [typeof(Delegate), typeof(Delegate)])
            ?? throw new MissingMethodException(typeof(Delegate).FullName, name);

    internal static void EmitOrReturn(MethodBodyGenerator host)
    {
        var il = host.ILGenerator;
        var method = host.MethodSymbol;
        if (method.ContainingSymbol is not SourceEventSymbol { BackingField: SourceFieldSymbol backingField } source)
        {
            il.Emit(OpCodes.Ret);
            return;
        }

        var generator = host.MethodGenerator;
        var storage = generator.TypeGenerator.CodeGen.RuntimeSymbolResolver.GetFieldInfo(backingField);
        var delegateType = generator.ResolveClrType(source.Type);
        var isStatic = source.IsStatic;
        if (!isStatic)
        {
            // Keep the receiver for the store after reading the current delegate.
            il.Emit(OpCodes.Ldarg_0);
            il.Emit(OpCodes.Dup);
        }

        il.Emit(isStatic ? OpCodes.Ldsfld : OpCodes.Ldfld, storage);
        il.Emit(isStatic ? OpCodes.Ldarg_0 : OpCodes.Ldarg_1);
        il.Emit(OpCodes.Call, method.MethodKind == MethodKind.EventAdd ? Combine : Remove);
        il.Emit(OpCodes.Castclass, delegateType);
        il.Emit(isStatic ? OpCodes.Stsfld : OpCodes.Stfld, storage);
        il.Emit(OpCodes.Ret);
    }
}
