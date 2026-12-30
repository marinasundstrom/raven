using System;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TypeQueryEmission
{
    private static readonly MethodInfo FromHandle = typeof(Type).GetMethod(nameof(Type.GetTypeFromHandle), [typeof(RuntimeTypeHandle)])
        ?? throw new InvalidOperationException("Failed to resolve Type.GetTypeFromHandle(RuntimeTypeHandle).");

    internal static void EmitName(IILBuilder il, BoundNameOfExpression expression) =>
        il.Emit(OpCodes.Ldstr, expression.Name);

    internal static void EmitType(Generator host, BoundTypeOfExpression expression)
    {
        var il = host.ILGenerator;
        var result = expression.SystemType.SpecialType;
        var operand = host.ResolveClrType(expression.OperandType);
        if (result == SpecialType.System_Int32)
        {
            il.Emit(OpCodes.Sizeof, operand);
            return;
        }

        // Preserve the definition token for an explicitly open generic operand.
        if (expression.OperandType is not NamedTypeSymbol named ||
            !(named.IsUnboundGenericType || operand.IsGenericTypeDefinition))
            operand = Generator.InstantiateType(operand);

        if (result == SpecialType.System_Type || host.Compilation.Options.RuntimeTypeOfContract is null)
        {
            EmitSystemType(il, operand);
            return;
        }

        var contract = host.MethodGenerator.TypeGenerator.CodeGen.TypeOfBinding;
        il.Emit(OpCodes.Call, host.GetMethodInfo(contract.CurrentGetter));
        il.Emit(OpCodes.Ldtoken, operand);
        il.Emit(OpCodes.Callvirt, host.GetMethodInfo(contract.Resolver));
    }

    // Exact union payload checks always compare CLR types, even with a custom provider.
    internal static void EmitSystemType(IILBuilder il, Type operand)
    {
        il.Emit(OpCodes.Ldtoken, operand);
        il.Emit(OpCodes.Call, FromHandle);
    }
}
