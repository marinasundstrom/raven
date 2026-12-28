using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// A conditional receiver belongs to the nearest non-null branch, even inside a lowered block.
internal sealed class ConditionalAccessEmission(Generator parent, IILocal receiver, Type? nullableOwner) : Generator(parent)
{
    internal static void ReadReceiver(Generator host)
    {
        for (Generator? current = host; current is not null; current = current.Parent)
        {
            if (current is ConditionalAccessEmission scope)
            {
                scope.Load();
                return;
            }
        }
        throw new InvalidOperationException("Conditional receiver outside a conditional access.");
    }

    private void Load()
    {
        if (nullableOwner is null)
        {
            ILGenerator.Emit(OpCodes.Ldloc, receiver);
            return;
        }

        ILGenerator.Emit(OpCodes.Ldloca, receiver);
        ILGenerator.Emit(OpCodes.Call, ValueConversionEmission.GetNullableGetValueOrDefault(nullableOwner));
    }

    internal static void EmitAccess(ExpressionGenerator host, BoundConditionalAccessExpression access, bool preserveResult)
    {
        var type = access.Receiver.Type!;
        var clr = host.ResolveClrType(type);
        var nullable = type.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType;
        var il = host.ILGenerator;
        host.EmitPreservedValue(access.Receiver);
        var local = AssignmentEmission.Save(host, clr);
        var absent = il.DefineLabel();
        if (nullable)
        {
            il.Emit(OpCodes.Ldloca, local);
            il.Emit(OpCodes.Call, ValueConversionEmission.GetNullableHasValueGetter(clr));
        }
        else
            il.Emit(OpCodes.Ldloc, local);
        il.Emit(OpCodes.Brfalse, absent);

        var scope = new ConditionalAccessEmission(host, local, nullable ? clr : null);
        var branch = access.WhenNotNull;
        if (!preserveResult)
        {
            StatementValueEmission.EmitExpression(scope, branch);
            il.MarkLabel(absent);
            host.MethodBodyGenerator.EmitDebugNop();
            return;
        }

        new ExpressionGenerator(scope, branch).Emit();
        if (access.Type is NullableTypeSymbol result &&
            result.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType &&
            SymbolEqualityComparer.Default.Equals(branch.Type.UnwrapLiteralType(), result.UnderlyingType))
        {
            il.Emit(OpCodes.Newobj, ValueConversionEmission.GetNullableConstructor(
                host.ResolveClrType(result), host.ResolveClrType(result.UnderlyingType)));
        }

        var done = il.DefineLabel();
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(absent);
        host.EmitDefaultValue(access.Type!);
        il.MarkLabel(done);
    }
}
