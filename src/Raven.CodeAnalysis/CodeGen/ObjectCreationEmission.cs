using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ObjectCreationEmission
{
    internal static void Emit(ExpressionGenerator host, BoundObjectCreationExpression node)
    {
        var constructor = node.Constructor;
        var receiver = node.Receiver;
        if (constructor.OriginalDefinition?.UnderlyingSymbol is SynthesizedDefaultValueTypeConstructorSymbol)
        {
            if (receiver is null)
                host.EmitDefaultValue(node.Type!);
            else
            {
                host.EmitExpression(receiver, emitAddress: true);
                host.ILGenerator.Emit(OpCodes.Initobj, host.ResolveClrType(node.Type!));
            }
            return;
        }

        if (receiver is not null)
            host.EmitExpression(receiver, emitAddress: constructor.ContainingType?.IsValueType == true);

        var parameters = constructor.Parameters;
        var index = 0;
        foreach (var argument in node.Arguments)
            InvocationArgumentEmission.Emit(host, argument, parameters[index++]);

        if (index == 0 && parameters is [{ RefKind: RefKind.None, Type.SpecialType: SpecialType.System_Unit }])
            host.EmitUnitValue();

        var info = Resolve(host, constructor, node.Type);
        if (CodeGenFlags.PrintDebug)
            DebugUtils.PrintDebug($"[CodeGen:CtorEmit] {constructor} target={node.Type} -> {info.DeclaringType?.FullName}::.ctor");

        host.ILGenerator.Emit(receiver is null ? OpCodes.Newobj : OpCodes.Call, info);
    }

    private static ConstructorInfo Resolve(ExpressionGenerator host, MethodSymbol symbol, TypeSymbol? target)
    {
        var info = host.GetConstructorInfo(symbol);
        var codeGen = host.MethodGenerator.TypeGenerator.CodeGen;
        if (target is null || codeGen.IsMetadataConstructorProxy(info) || info.DeclaringType is null)
            return info;

        var owner = Generator.InstantiateType(host.ResolveClrType(target));
        if (owner == info.DeclaringType)
            return info;

        // Preserve the selected overload even when substitution makes signatures identical.
        var original = symbol.OriginalDefinition is SourceMethodSymbol source &&
            host.GetMemberBuilder(source) is ConstructorInfo definition ? definition : info;
        return RuntimeMemberMapping.TryMapConstructor(owner, original) ??
            RuntimeMemberLookup.TryResolveConstructor(symbol, owner, codeGen) ??
            RuntimeMemberLookup.FindConstructorByParameters(symbol, owner, codeGen) ?? info;
    }
}
