using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PropertyAccessEmission
{
    internal static void Read(ExpressionGenerator host, PropertySymbol property, BoundExpression? receiver,
        bool receiverAlreadyLoaded, bool discard)
    {
        var constraint = EmitReceiver(host, receiver, property, receiverAlreadyLoaded);
        if (receiver?.Type is ArrayTypeSymbol { IsSZArray: true } &&
            property.ContainingType?.SpecialType == SpecialType.System_Array && property.Name == "Length")
        {
            host.ILGenerator.Emit(OpCodes.Ldlen);
            host.ILGenerator.Emit(OpCodes.Conv_I4);
        }
        else
        {
            EmitAccessorCall(host, property, Getter(property), receiver, constraint);
        }

        if (discard)
            host.ILGenerator.Emit(OpCodes.Pop);
    }

    internal static void Write(ExpressionGenerator host, BoundPropertyAssignmentExpression assignment)
    {
        var property = assignment.Property;
        var constraint = EmitReceiver(host, assignment.Receiver, property, false);
        EmitValue(host, property, assignment.Right, assignment.Receiver, constraint);
        EmitAccessorCall(host, property, Setter(property), assignment.Receiver, constraint);
    }

    internal static void EmitIndexer(ExpressionGenerator host, BoundIndexerAccessExpression access,
        BoundExpression? value, bool receiverAlreadyLoaded)
    {
        var property = access.Indexer;
        var constraint = EmitReceiver(host, access.Receiver, property, receiverAlreadyLoaded);
        foreach (var argument in access.Arguments)
            host.EmitRequiredValue(argument);

        if (value is not null)
            EmitValue(host, property, value, access.Receiver, constraint);

        EmitAccessorCall(host, property, value is null ? Getter(property) : Setter(property), access.Receiver, constraint);
    }

    private static void EmitValue(ExpressionGenerator host, PropertySymbol property, BoundExpression value,
        BoundExpression? receiver, Type? constraint)
    {
        if (!CollectionEvaluation.MayEnumerate(value) || (property.IsStatic && !property.IsExtensionProperty && !property.IsIndexer))
        {
            EmitConvertedValue(host, property, value);
            return;
        }

        var parameters = property.Parameters;
        var indices = new IILocal[parameters.Length];
        for (var i = indices.Length - 1; i >= 0; i--)
            indices[i] = AssignmentEmission.Save(host, host.ResolveClrType(parameters[i].Type));

        IILocal? owner = null;
        if (property.IsExtensionProperty)
            owner = AssignmentEmission.Save(host, host.ResolveClrType(receiver!.Type!));
        else if (!property.IsStatic)
        {
            var type = constraint ?? host.ResolveClrType(property.ContainingType!);
            owner = AssignmentEmission.Save(host, constraint is not null || property.ContainingType!.IsValueType ? type.MakeByRefType() : type);
        }

        EmitConvertedValue(host, property, value);
        var result = AssignmentEmission.Save(host, host.ResolveClrType(property.Type));
        if (owner is not null)
            host.ILGenerator.Emit(OpCodes.Ldloc, owner);
        foreach (var index in indices)
            host.ILGenerator.Emit(OpCodes.Ldloc, index);
        host.ILGenerator.Emit(OpCodes.Ldloc, result);
    }

    private static void EmitConvertedValue(ExpressionGenerator host, PropertySymbol property, BoundExpression value)
    {
        host.EmitRequiredValue(value);
        if (value.Type is { } type && ValueConversionEmission.ShouldBoxForReferenceTarget(type, property.Type))
            host.ILGenerator.Emit(OpCodes.Box, host.ResolveClrType(type));
    }

    private static MethodSymbol Getter(PropertySymbol property)
        => property.GetMethod ?? throw new InvalidOperationException($"Property '{property.Name}' does not have a getter.");

    private static MethodSymbol Setter(PropertySymbol property)
        => property.SetMethod ?? throw new InvalidOperationException($"Property '{property.Name}' does not have a setter.");

    // A constrained call needs the address before the arguments, and the prefix immediately before the call.
    private static Type? EmitReceiver(ExpressionGenerator host, BoundExpression? receiver, PropertySymbol property, bool receiverAlreadyLoaded)
    {
        if (property.IsExtensionProperty)
        {
            if (!receiverAlreadyLoaded)
                host.EmitPreservedValue(receiver ?? throw new InvalidOperationException($"Extension property '{property.Name}' requires a receiver."));
            return null;
        }

        if (property.IsStatic)
            return null;

        if (receiver?.Type is TypeParameterSymbol parameter &&
            !BoundReceiverFacts.IsBaseReceiver(receiver))
        {
            var type = Generator.InstantiateType(host.ResolveClrType(parameter));
            if (property.ContainingType!.TypeKind != TypeKind.Interface ||
                (parameter.ConstraintKind & TypeParameterConstraintKind.ReferenceType) != 0)
            {
                ReceiverAddressEmission.EmitReceiver(host, receiver, property, receiverAlreadyLoaded);
                host.ILGenerator.Emit(OpCodes.Box, type);
                return null;
            }

            if (!receiverAlreadyLoaded && ReceiverAddressEmission.TryEmitConstrained(host, receiver))
                return type;

            if (!receiverAlreadyLoaded)
                host.EmitPreservedValue(receiver);

            var temporary = host.ILGenerator.DeclareLocal(type);
            host.ILGenerator.Emit(OpCodes.Stloc, temporary);
            host.ILGenerator.Emit(OpCodes.Ldloca, temporary);
            return type;
        }

        if (property.ContainingType!.IsValueType)
        {
            if (!receiverAlreadyLoaded)
            {
                if (ReceiverAddressEmission.TryEmit(host, receiver))
                    return null;
                if (receiver is null)
                    throw new InvalidOperationException($"Instance property '{property.Name}' requires a receiver.");
                host.EmitPreservedValue(receiver);
            }

            ReceiverAddressEmission.SpillValue(host, receiver?.Type, property.ContainingType);
            return null;
        }

        ReceiverAddressEmission.EmitReceiver(host, receiver, property, receiverAlreadyLoaded);
        return null;
    }

    private static void EmitAccessorCall(ExpressionGenerator host, PropertySymbol property, MethodSymbol accessor, BoundExpression? receiver, Type? constraint)
    {
        var method = host.GetMethodInfo(accessor);
        if (property.IsStatic && accessor.IsAbstract && property.ContainingType?.TypeKind == TypeKind.Interface &&
            receiver?.Type is TypeParameterSymbol parameter)
            constraint = host.ResolveClrType(parameter);

        if (constraint is not null)
            host.ILGenerator.Emit(OpCodes.Constrained, constraint);

        var baseCall = BoundReceiverFacts.IsBaseReceiver(receiver);
        if (baseCall)
            method = host.ResolveBaseCall(accessor, method);
        var direct = property.IsExtensionProperty || property.IsStatic || property.ContainingType!.IsValueType || baseCall;
        host.ILGenerator.Emit(direct ? OpCodes.Call : OpCodes.Callvirt, method);
    }
}
