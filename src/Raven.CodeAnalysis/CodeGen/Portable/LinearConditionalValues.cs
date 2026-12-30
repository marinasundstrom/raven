using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearConditionalValues(LinearBodyTypes types, LinearBodyMembers members,
    LinearBodyLocals locals, LinearBodyBuilder builder)
{
    internal bool Block<T>(ref T emitter, BoundBlockExpression block, bool boundary) where T : LinearConditionalEmitter
    {
        if (!block.LocalsToDispose.IsEmpty)
            return emitter.RejectConditional("value block scope disposal", block);
        var statements = block.Statements.ToImmutableArray();
        if (statements.IsEmpty || statements[^1] is not BoundExpressionStatement trailing ||
            trailing.Expression.Type is not { } input || !types.TryType(input, false, out var storage) ||
            types.Capabilities?.Allows(storage) == false)
            return emitter.RejectConditional("value block requires a supported trailing value expression", block);

        // Earlier operands on the stack prevent an exit from the enclosing method.
        if (!boundary && LinearBodyStatements.FirstExit(statements) is { } exit)
            return emitter.RejectConditional("value block cannot exit its enclosing expression", exit);
        foreach (var prefix in statements.AsSpan()[..^1])
            if (!emitter.ConditionalStatement(prefix, boundary)) return false;
        return emitter.ConditionalValue(trailing.Expression, null, boundary);
    }

    internal bool Choose<T>(ref T emitter, BoundIfExpression conditional, SyntaxNode syntax, bool boundary) where T : LinearConditionalEmitter
    {
        var condition = conditional.Condition;
        var first = conditional.ThenBranch;
        if (conditional.ElseBranch is not { } second || condition.Type?.SpecialType != SpecialType.System_Boolean ||
            conditional.Type is not { } result || !types.TryType(result, false, out var storage) ||
            types.Capabilities?.Allows(storage) == false ||
            !SymbolEqualityComparer.Default.Equals(first.Type, result) || !SymbolEqualityComparer.Default.Equals(second.Type, result))
            return emitter.RejectConditional("lowered expression BoundIfExpression", conditional);

        var alternative = builder.DefineLabel();
        var joined = builder.DefineLabel();
        if (!emitter.ConditionalBranch(condition, alternative, syntax, boundary) ||
            !emitter.ConditionalValue(first, result, boundary)) return false;
        builder.Emit(LinearInstructionKind.Branch, syntax, joined);
        builder.Emit(LinearInstructionKind.Label, syntax, alternative);
        if (!emitter.ConditionalValue(second, result, boundary)) return false;
        builder.Emit(LinearInstructionKind.Label, syntax, joined);
        return true;
    }

    internal bool Coalesce<T>(ref T emitter, BoundNullCoalesceExpression expression, SyntaxNode syntax, bool boundary) where T : LinearConditionalEmitter
    {
        var target = types.Capabilities;
        if (expression.Left.Type?.IsReferenceType != true || target?.Allows(LinearInstructionKind.ReferenceIsNull) != true ||
            expression.Type is not { } result || !types.TryType(result, false, out var storage) || !target.Allows(storage))
            return emitter.RejectConditional("lowered expression BoundNullCoalesceExpression", expression);
        var fallback = expression.Right;
        if (fallback is BoundReturnExpression && !boundary)
            return emitter.RejectConditional("coalescing return requires a statement boundary", expression);

        var joined = builder.DefineLabel();
        if (!emitter.ConditionalValue(expression.Left, null, boundary)) return false;
        builder.Emit(LinearInstructionKind.Duplicate, syntax);
        builder.Emit(LinearInstructionKind.ReferenceIsNull, syntax);
        builder.Emit(LinearInstructionKind.BranchFalse, syntax, joined);
        // The original null is gone before evaluating the fallback.
        builder.Emit(LinearInstructionKind.Pop, syntax);
        if (fallback is BoundReturnExpression returned)
        {
            if (!emitter.ConditionalStatement(new BoundReturnStatement(returned.Expression), boundary)) return false;
        }
        else if (!emitter.ConditionalValue(fallback, result, boundary)) return false;
        builder.Emit(LinearInstructionKind.Label, syntax, joined);
        return true;
    }

    internal bool Carrier<T>(ref T emitter, BoundCarrierConditionalAccessExpression access, SyntaxNode syntax, bool boundary) where T : LinearConditionalEmitter
    {
        var result = access.ResultType;
        if (types.Capabilities is not { AllowsCasePatterns: true } target ||
            access.CarrierKind is not (BoundCarrierKind.Result or BoundCarrierKind.Optional) ||
            !SymbolEqualityComparer.Default.Equals(access.Receiver.Type, result) ||
            !SymbolEqualityComparer.Default.Equals(access.WhenPresent.Type, result))
            return emitter.RejectConditional("lowered expression BoundCarrierConditionalAccessExpression", access);

        var tryPresent = access.ResultTryGetValueForOkCaseMethod ?? access.OptionTryGetValueMethod;
        var getPayload = access.ReceiverResultOkValueGetter ?? access.OptionSomeValueGetter;
        if (tryPresent is not { Parameters: [{ RefKind: RefKind.Out } output] } ||
            getPayload is null || !members.SupportsInstanceCall(tryPresent) || !members.SupportsInstanceCall(getPayload))
            return emitter.RejectConditional("unsupported conditional carrier access", access);

        var present = output.Type;
        if (!types.TryType(result, false, out var carrierType) || !target.Allows(carrierType) ||
            !types.TryType(present, false, out var presentType) || !target.Allows(presentType) ||
            !types.TryType(access.PayloadType, false, out var payloadType) || !target.Allows(payloadType))
            return emitter.RejectConditional("unsupported conditional carrier access", access);
        if (!emitter.ConditionalValue(access.Receiver, null, boundary)) return false;

        // Keep the original failure or absence unless the case test succeeds.
        var carrierSlot = LinearOperands.Store(builder, locals, carrierType, syntax);
        var presentSlot = locals.Reserve(presentType);
        var payloadSlot = locals.Reserve(payloadType);
        var joined = builder.DefineLabel();
        builder.Emit(result.IsValueType ? LinearInstructionKind.LocalAddress : LinearInstructionKind.LoadLocal, syntax, carrierSlot);
        builder.Emit(LinearInstructionKind.LocalAddress, syntax, presentSlot);
        builder.Emit(LinearBodyMembers.InstanceCallKind(tryPresent), syntax, method: tryPresent);
        builder.Emit(LinearInstructionKind.BranchFalse, syntax, joined);
        builder.Emit(present.IsValueType ? LinearInstructionKind.LocalAddress : LinearInstructionKind.LoadLocal, syntax, presentSlot);
        builder.Emit(LinearBodyMembers.InstanceCallKind(getPayload), syntax, method: getPayload);
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, payloadSlot);
        locals.Bind(access.PayloadLocal, payloadSlot);
        var success = emitter.ConditionalValue(access.WhenPresent, null, boundary);
        locals.Unbind(access.PayloadLocal);
        if (!success) return false;
        builder.Emit(LinearInstructionKind.StoreLocal, syntax, carrierSlot);
        builder.Emit(LinearInstructionKind.Label, syntax, joined);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, carrierSlot);
        return true;
    }
}
