using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ArrayAccessEmission
{
    private static readonly MethodInfo GetOffset = typeof(Index).GetMethod(nameof(Index.GetOffset), [typeof(int)])
        ?? throw new InvalidOperationException("Failed to resolve Index.GetOffset(int).");

    internal static void Read(ExpressionGenerator host, BoundArrayAccessExpression access, bool receiverAlreadyLoaded = false)
    {
        var type = EmitOperands(host, access, receiverAlreadyLoaded);
        if (type.IsSZArray)
            Load(host, type.ElementType);
        else
            EmitAccessor(host, type, "Get");
    }

    internal static void Address(ExpressionGenerator host, BoundArrayAccessExpression access, bool constrainedReceiver = false)
    {
        var type = EmitOperands(host, access, false);
        if (type.IsSZArray)
        {
            // A constrained call cannot replace a covariant reference element.
            if (constrainedReceiver)
                host.ILGenerator.Emit(OpCodes.Readonly);
            host.ILGenerator.Emit(OpCodes.Ldelema, host.ResolveClrType(type.ElementType));
        }
        else
            EmitAccessor(host, type, "Address");
    }

    internal static void Assign(ExpressionGenerator host, BoundArrayAccessExpression access, BoundExpression value)
    {
        var type = EmitOperands(host, access, false);
        if (BoundNodeFacts.RequiresEmptyStack(value))
        {
            var indices = new IILocal[type.Rank];
            for (var i = indices.Length - 1; i >= 0; i--)
                indices[i] = AssignmentEmission.Save(host, typeof(int));
            var array = AssignmentEmission.Save(host, host.ResolveClrType(type));
            host.EmitRequiredValue(value);
            var result = AssignmentEmission.Save(host, host.ResolveClrType(type.ElementType));
            host.ILGenerator.Emit(OpCodes.Ldloc, array);
            foreach (var index in indices)
                host.ILGenerator.Emit(OpCodes.Ldloc, index);
            host.ILGenerator.Emit(OpCodes.Ldloc, result);
        }
        else
        {
            host.EmitRequiredValue(value);
        }

        if (type.IsSZArray)
            Store(host, type.ElementType);
        else
            EmitAccessor(host, type, "Set");
    }

    private static ArrayTypeSymbol EmitOperands(ExpressionGenerator host, BoundArrayAccessExpression access, bool receiverAlreadyLoaded)
    {
        if (access.Receiver.Type is not ArrayTypeSymbol type)
            throw new InvalidOperationException("Array access requires an array receiver.");

        if (!receiverAlreadyLoaded)
            host.EmitExpression(access.Receiver);

        var il = host.ILGenerator;
        foreach (var argument in access.Indices)
        {
            if (argument is BoundIndexExpression index)
            {
                if (!type.IsSZArray)
                    throw new NotSupportedException("Multidimensional arrays do not support System.Index operands.");
                if (index.IsFromEnd)
                {
                    il.Emit(OpCodes.Dup);
                    il.Emit(OpCodes.Ldlen);
                    il.Emit(OpCodes.Conv_I4);
                }
                host.EmitPreservedValue(index.Value);
                if (index.IsFromEnd)
                    il.Emit(OpCodes.Sub);
            }
            else if (type.IsSZArray && argument.Type is NamedTypeSymbol { Name: "Index" } named &&
                     named.ToFullyQualifiedMetadataName() == "System.Index")
            {
                // Computing the index can replace the receiver local. Keep its original value.
                var receiver = il.DeclareLocal(host.ResolveClrType(type));
                il.Emit(OpCodes.Dup);
                il.Emit(OpCodes.Stloc, receiver);
                var offset = il.DeclareLocal(typeof(Index));
                host.EmitPreservedValue(argument);
                il.Emit(OpCodes.Stloc, offset);
                il.Emit(OpCodes.Ldloca, offset);
                il.Emit(OpCodes.Ldloc, receiver);
                il.Emit(OpCodes.Ldlen);
                il.Emit(OpCodes.Conv_I4);
                il.Emit(OpCodes.Call, GetOffset);
            }
            else
            {
                host.EmitPreservedValue(argument);
            }
        }
        return type;
    }

    private static void EmitAccessor(Generator host, ArrayTypeSymbol type, string name)
    {
        var rank = type.Rank;
        if (rank == 1)
            host.MethodGenerator.TypeGenerator.CodeGen.HasNonVectorArrayAccessors = true;

        var store = name == "Set";
        var parameters = new Type[rank + (store ? 1 : 0)];
        for (var i = 0; i < rank; i++)
            parameters[i] = typeof(int);
        if (store)
            parameters[rank] = host.ResolveClrType(type.ElementType);

        var runtime = host.ResolveClrType(type);
        var method = runtime.GetMethod(name, parameters)
            ?? throw new NotSupportedException($"Unable to resolve multidimensional array method '{name}' on '{runtime}'.");
        host.ILGenerator.Emit(OpCodes.Call, method);
    }

    internal static void Load(Generator host, TypeSymbol element)
    {
        var il = host.ILGenerator;
        switch (element.SpecialType)
        {
            case SpecialType.System_SByte:
                il.Emit(OpCodes.Ldelem_I1);
                break;
            case SpecialType.System_Byte or SpecialType.System_Boolean:
                il.Emit(OpCodes.Ldelem_U1);
                break;
            case SpecialType.System_Char when host.Compilation.Options.UseGraphemeChar:
                il.Emit(OpCodes.Ldelem, host.ResolveClrType(element));
                break;
            case SpecialType.System_Char when host.Compilation.Options.UseUnicodeScalarChar:
                il.Emit(OpCodes.Ldelem_U4);
                break;
            case SpecialType.System_Int16:
                il.Emit(OpCodes.Ldelem_I2);
                break;
            case SpecialType.System_UInt16 or SpecialType.System_Char:
                il.Emit(OpCodes.Ldelem_U2);
                break;
            case SpecialType.System_Int32:
                il.Emit(OpCodes.Ldelem_I4);
                break;
            case SpecialType.System_UInt32:
                il.Emit(OpCodes.Ldelem_U4);
                break;
            case SpecialType.System_Int64 or SpecialType.System_UInt64:
                il.Emit(OpCodes.Ldelem_I8);
                break;
            case SpecialType.System_Single:
                il.Emit(OpCodes.Ldelem_R4);
                break;
            case SpecialType.System_Double:
                il.Emit(OpCodes.Ldelem_R8);
                break;
            case SpecialType.System_IntPtr or SpecialType.System_UIntPtr:
                il.Emit(OpCodes.Ldelem_I);
                break;
            case var _ when element is not TypeParameterSymbol && !element.IsValueType:
                il.Emit(OpCodes.Ldelem_Ref);
                break;
            default:
                il.Emit(OpCodes.Ldelem, host.ResolveClrType(element));
                break;
        }
    }

    internal static void Store(Generator host, TypeSymbol element)
    {
        var il = host.ILGenerator;
        switch (element.SpecialType)
        {
            case SpecialType.System_SByte or SpecialType.System_Byte or SpecialType.System_Boolean:
                il.Emit(OpCodes.Stelem_I1);
                break;
            case SpecialType.System_Char when host.Compilation.Options.UseGraphemeChar:
                il.Emit(OpCodes.Stelem, host.ResolveClrType(element));
                break;
            case SpecialType.System_Char when host.Compilation.Options.UseUnicodeScalarChar:
                il.Emit(OpCodes.Stelem_I4);
                break;
            case SpecialType.System_Int16 or SpecialType.System_UInt16 or SpecialType.System_Char:
                il.Emit(OpCodes.Stelem_I2);
                break;
            case SpecialType.System_Int32 or SpecialType.System_UInt32:
                il.Emit(OpCodes.Stelem_I4);
                break;
            case SpecialType.System_Int64 or SpecialType.System_UInt64:
                il.Emit(OpCodes.Stelem_I8);
                break;
            case SpecialType.System_Single:
                il.Emit(OpCodes.Stelem_R4);
                break;
            case SpecialType.System_Double:
                il.Emit(OpCodes.Stelem_R8);
                break;
            case SpecialType.System_IntPtr or SpecialType.System_UIntPtr:
                il.Emit(OpCodes.Stelem_I);
                break;
            case var _ when element is TypeParameterSymbol || element.IsValueType:
                il.Emit(OpCodes.Stelem, host.ResolveClrType(element));
                break;
            default:
                il.Emit(OpCodes.Stelem_Ref);
                break;
        }
    }
}
