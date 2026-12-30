using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearPatternAssignments(MethodSymbol source, LinearBodyTypes types,
    LinearBodyMembers members, LinearPatternBindings bindings, LinearBodyBuilder builder)
{
    internal bool Bind<T>(ref T emitter, BoundDesignator designator, TypeSymbol input, SyntaxNode syntax) where T : LinearPatternAssignmentEmitter
    {
        if (!bindings.TryBind(designator, input, syntax, out var slot))
            return emitter.RejectBinding("unsupported pattern binding", syntax);
        if (designator is BoundSingleVariableDesignator variable &&
            source.ContainingType is SynthesizedAsyncStateMachineTypeSymbol machine &&
            machine.TryGetHoistedLocalField(variable.Local, out var member))
        {
            if (!members.SupportsField(member) || !emitter.HoistedReceiver(machine, syntax))
                return emitter.RejectBinding("unsupported hoisted pattern binding", syntax);
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, slot);
            builder.Add(new(LinearInstructionKind.StoreField, syntax, Field: member));
        }
        return true;
    }

    internal bool Discard<T>(ref T emitter, BoundExpression value, SyntaxNode syntax, bool atStatementBoundary) where T : LinearPatternAssignmentEmitter
    {
        if (value is BoundUnitExpression) return true;
        if (!emitter.PatternValue(value, null, atStatementBoundary, false)) return false;
        if (value is BoundInvocationExpression call)
        {
            if (!types.ReturnsValue(call.Method)) return true;
        }
        else if (value.Type is not { } input || !types.TryType(input, false, out _))
            return emitter.RejectBinding("unsupported discarded result", syntax);
        builder.Emit(LinearInstructionKind.Pop, syntax);
        return true;
    }

    internal bool Declare<T>(ref T emitter, BoundDeclarationPattern pattern, BoundExpression value,
        SyntaxNode syntax, bool atStatementBoundary) where T : LinearPatternAssignmentEmitter
    {
        var input = pattern.DeclaredType;
        return emitter.PatternValue(value, input, atStatementBoundary, true) &&
            Bind(ref emitter, pattern.Designator, input, syntax);
    }

    internal bool Deconstruct<T>(ref T emitter, BoundDeconstructPattern pattern, BoundExpression value,
        SyntaxNode syntax, bool atStatementBoundary) where T : LinearPatternAssignmentEmitter
    {
        if (value.Type is not { } input)
            return emitter.RejectBinding("unsupported deconstruction receiver", syntax);
        var target = pattern.ReceiverType;
        var receiver = value;
        if (!CallableSignature.SameStorageType(input, target))
        {
            var conversion = emitter.PatternConversion(input, target);
            if (!conversion.IsImplicit || !conversion.IsReference)
                return emitter.RejectBinding("unsupported deconstruction receiver", syntax);
            receiver = new BoundConversionExpression(value, target, conversion);
        }
        // No output addresses are on the stack while evaluating the receiver.
        if (!emitter.PatternValue(receiver, null, atStatementBoundary, true)) return false;
        if (bindings.Deconstruct(pattern, members, syntax, out var firstOutput) is { } detail)
            return emitter.RejectBinding(detail, syntax);
        var parameters = pattern.DeconstructMethod.Parameters;
        var arguments = pattern.Arguments;
        for (var index = 0; index < arguments.Length; index++)
        {
            var argument = arguments[index];
            if (argument is BoundDiscardPattern) continue;
            if (argument is not BoundDeclarationPattern binding ||
                !CallableSignature.SameStorageType(parameters[index].Type, binding.DeclaredType))
                return emitter.RejectBinding("only simple bindings in deconstruction assignments", syntax);
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, firstOutput + index);
            if (!Bind(ref emitter, binding.Designator, binding.DeclaredType, syntax)) return false;
        }
        return true;
    }
}
