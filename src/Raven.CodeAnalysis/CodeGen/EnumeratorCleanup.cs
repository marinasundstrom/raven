using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class EnumeratorCleanup
{
    internal static MethodSymbol? Resolve(Compilation compilation, TypeSymbol type, out bool runtimeCheck)
    {
        var contract = compilation.Options.RuntimeDisposalContract;
        MethodSymbol? dispose = null;
        runtimeCheck = false;
        if (contract is not { UseExceptionHandling: false })
        {
            UseDisposalUtilities.TryResolveUseDisposeMethod(compilation, type, false, out dispose, out _);
            if (dispose is null && contract is null && !type.IsValueType &&
                type is not NamedTypeSymbol { IsClosed: true } &&
                compilation.GetTypeByMetadataName("System.IDisposable") is { } disposable)
            {
                runtimeCheck = UseDisposalUtilities.TryResolveUseDisposeMethod(compilation, disposable, false, out dispose, out _);
            }
        }
        return dispose;
    }

    internal static void Finish(Generator host, IILocal cursor, TypeSymbol type, MethodSymbol dispose, bool runtimeCheck)
    {
        var il = host.ILGenerator;
        il.BeginFinallyBlock();
        var method = host.GetMethodInfo(dispose);
        if (type.IsValueType)
        {
            il.Emit(OpCodes.Ldloca, cursor);
            il.Emit(OpCodes.Constrained, host.ResolveClrType(type));
            il.Emit(OpCodes.Callvirt, method);
        }
        else
        {
            var resource = cursor;
            if (runtimeCheck)
            {
                var owner = host.ResolveClrType(dispose.ContainingType!);
                resource = il.DeclareLocal(owner);
                il.Emit(OpCodes.Ldloc, cursor);
                il.Emit(OpCodes.Isinst, owner);
                il.Emit(OpCodes.Stloc, resource);
            }

            var skip = il.DefineLabel();
            il.Emit(OpCodes.Ldloc, resource);
            il.Emit(OpCodes.Brfalse, skip);
            il.Emit(OpCodes.Ldloc, resource);
            il.Emit(OpCodes.Callvirt, method);
            il.MarkLabel(skip);
        }
        il.EndExceptionBlock();
    }
}
