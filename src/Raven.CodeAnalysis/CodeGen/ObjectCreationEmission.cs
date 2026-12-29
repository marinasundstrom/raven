using System;
using System.Collections.Generic;
using System.Linq;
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

        var parameters = constructor.Parameters;
        var index = 0;
        if (receiver is BoundSelfExpression self)
            index = EmitInitializerArguments(host, node, self);
        else
        {
            if (receiver is not null)
                host.EmitExpression(receiver, emitAddress: constructor.ContainingType?.IsValueType == true);

            foreach (var argument in node.Arguments)
                InvocationArgumentEmission.Emit(host, argument, parameters[index++]);
        }

        if (index == 0 && parameters is [{ RefKind: RefKind.None, Type.SpecialType: SpecialType.System_Unit }])
            host.EmitUnitValue();

        var info = Resolve(host, constructor, node.Type);
        if (CodeGenFlags.PrintDebug)
            DebugUtils.PrintDebug($"[CodeGen:CtorEmit] {constructor} target={node.Type} -> {info.DeclaringType?.FullName}::.ctor");

        host.ILGenerator.Emit(receiver is null ? OpCodes.Newobj : OpCodes.Call, info);
    }

    private static int EmitInitializerArguments(ExpressionGenerator host, BoundObjectCreationExpression node, BoundSelfExpression self)
    {
        var arguments = node.Arguments as IReadOnlyList<BoundExpression> ?? node.Arguments.ToArray();
        var parameters = node.Constructor.Parameters;
        var count = arguments.Count;
        while (count > 0 && !BoundNodeFacts.RequiresEmptyStack(arguments[count - 1]))
            count--;

        // Loading self has no side effects. Keep it off the stack until the last protected argument.
        var slots = count == 0 ? [] : new IILocal[count];
        for (var i = 0; i < count; i++)
        {
            var parameter = parameters[i];
            InvocationArgumentEmission.Emit(host, arguments[i], parameter);
            var type = host.ResolveClrType(parameter.Type);
            slots[i] = AssignmentEmission.Save(host, RefKindFacts.IsByRef(parameter.RefKind) && !type.IsByRef ? type.MakeByRefType() : type);
        }

        host.EmitExpression(self, emitAddress: node.Constructor.ContainingType?.IsValueType == true);
        foreach (var slot in slots)
            host.ILGenerator.Emit(OpCodes.Ldloc, slot);
        for (var i = count; i < arguments.Count; i++)
            InvocationArgumentEmission.Emit(host, arguments[i], parameters[i]);

        return arguments.Count;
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
