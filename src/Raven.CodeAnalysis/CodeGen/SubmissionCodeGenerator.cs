using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Scripting;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

/// <summary>
/// Emits the runtime bridge for compiler-owned submission symbols.
/// </summary>
internal static class SubmissionCodeGenerator
{
    internal static bool TryEmitVariableLoad(
        Generator generator,
        LocalSymbol local,
        out EmitInfo emitInfo)
    {
        if (local is not SubmissionVariableSymbol variable)
        {
            emitInfo = default;
            return false;
        }

        var il = generator.ILGenerator;
        il.Emit(OpCodes.Ldc_I4, variable.Slot);
        il.Emit(OpCodes.Call, RuntimeMethods.Get.MakeGenericMethod(generator.ResolveClrType(variable.Type)));
        emitInfo = EmitInfo.ForValue(variable);
        return true;
    }

    internal static bool TryEmitCurrentVariableStore(
        Generator generator,
        LocalSymbol local,
        IILocal value)
    {
        if (!generator.Compilation.TryGetSubmissionVariable(local, out var variable))
            return false;

        EmitVariableStore(generator, variable, value);
        return true;
    }

    internal static bool TryEmitResultStore(
        Generator generator,
        LocalSymbol local,
        TypeSymbol resultType)
    {
        if (local is not SubmissionResultSymbol)
            return false;

        generator.ILGenerator.Emit(OpCodes.Call, RuntimeMethods.SetResult.MakeGenericMethod(generator.ResolveClrType(resultType)));
        return true;
    }

    internal static void EmitVariableStore(
        Generator generator,
        SubmissionVariableSymbol variable,
        IILocal value)
    {
        var il = generator.ILGenerator;
        il.Emit(OpCodes.Ldc_I4, variable.Slot);
        il.Emit(OpCodes.Ldloc, value);
        il.Emit(OpCodes.Call, RuntimeMethods.Set.MakeGenericMethod(generator.ResolveClrType(variable.Type)));
    }

    // Cache only definitions. Constructed methods can retain collectible submission types.
    private static class RuntimeMethods
    {
        internal static readonly MethodInfo Get = Resolve(nameof(SubmissionRuntime.Get));
        internal static readonly MethodInfo Set = Resolve(nameof(SubmissionRuntime.Set));
        internal static readonly MethodInfo SetResult = Resolve(nameof(SubmissionRuntime.SetResult));

        private static MethodInfo Resolve(string name) =>
            typeof(SubmissionRuntime).GetMethod(name, BindingFlags.Public | BindingFlags.Static)
                ?? throw new MissingMethodException(typeof(SubmissionRuntime).FullName, name);
    }
}
