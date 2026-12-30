using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearPatternBindings(LinearBodyTypes types, LinearBodyLocals locals, LinearBodyBuilder builder)
{
    internal string? Deconstruct(BoundDeconstructPattern pattern, LinearBodyMembers members, SyntaxNode syntax, out int firstOutput)
    {
        firstOutput = default;
        var method = pattern.DeconstructMethod;
        var parameters = method.Parameters;
        var target = types.Capabilities;
        if (target is null || method.IsStatic || method.IsExtensionMethod || !members.SupportsInstanceCall(method) ||
            parameters.Length != pattern.Arguments.Length ||
            !types.TryType(pattern.ReceiverType, false, out var receiverType) || !target.Allows(receiverType) ||
            !target.Allows(LinearInstructionKind.LocalAddress))
            return "unsupported deconstruction contract";

        var receiver = LinearOperands.Store(builder, locals, receiverType, syntax);
        builder.Emit(pattern.ReceiverType.IsValueType ? LinearInstructionKind.LocalAddress : LinearInstructionKind.LoadLocal, syntax, receiver);

        // Reserve all outputs consecutively before recursive pattern matching can allocate more slots.
        firstOutput = receiver + 1;
        foreach (var parameter in parameters)
        {
            if (parameter.RefKind != RefKind.Out || !types.TryType(parameter.Type, false, out var storage) || !target.Allows(storage))
                return "unsupported deconstruction output";
            builder.Emit(LinearInstructionKind.LocalAddress, syntax, locals.Reserve(storage));
        }
        builder.Emit(LinearBodyMembers.InstanceCallKind(method), syntax, method: method);
        if (types.ReturnsValue(method))
            builder.Emit(LinearInstructionKind.Pop, syntax);
        return null;
    }

    internal bool TryBind(BoundDesignator designator, TypeSymbol input, SyntaxNode syntax, out int slot)
    {
        slot = default;
        if (designator is BoundDiscardDesignator)
        {
            builder.Emit(LinearInstructionKind.Pop, syntax);
            return true;
        }
        if (designator is not BoundSingleVariableDesignator variable ||
            !CallableSignature.SameStorageType(input, variable.Local.Type) ||
            !types.TryType(input, false, out var storage) || types.Capabilities?.Allows(storage) != true)
            return false;

        if (!locals.TryGetSlot(variable.Local, out slot))
        {
            slot = locals.Reserve(storage);
            locals.Bind(variable.Local, slot);
        }
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, slot);
        return true;
    }
}
