using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearCalls(MethodSymbol source, LinearBodyTypes types, LinearBodyMembers members, LinearBodyBuilder builder)
{
    internal BoundExpression? Capture(Symbol symbol) => symbol switch
    {
        NamedTypeSymbol { IsReferenceType: true } owner => new BoundSelfExpression(owner),
        // A suspension local lives in a state machine field. Snapshot its current value.
        LocalSymbol { IsMutable: false } local when source.ContainingType is SynthesizedAsyncStateMachineTypeSymbol machine &&
            machine.TryGetHoistedLocalField(local, out var field) => new BoundFieldAccess(field),
        LocalSymbol { IsMutable: false } local => new BoundLocalAccess(local),
        ParameterSymbol { IsMutable: false, RefKind: RefKind.None } parameter => new BoundParameterAccess(parameter),
        _ => null
    };

    private bool SupportsCapture(TypeSymbol type, EmissionCapabilities target) =>
        target.Allows(LinearInstructionKind.LoadCapture) && types.TryType(type, false, out var storage) && target.Allows(storage) &&
        (type.IsReferenceType || type is NamedTypeSymbol value && target.AllowsValueCapture(value) ||
            type is TypeParameterSymbol && target.AllowsGenericFunctionCaptures ||
            storage.Primitive is EmissionPrimitiveType.Int32 or EmissionPrimitiveType.Int64 or EmissionPrimitiveType.Single or
                EmissionPrimitiveType.Double or EmissionPrimitiveType.Boolean or EmissionPrimitiveType.Byte);

    internal bool Function<T>(ref T emitter, BoundFunctionExpression function, SyntaxNode syntax) where T : LinearCallEmitter
    {
        if (types.Capabilities is not { AllowsFunctionValues: true } target ||
            function.Symbol is not SourceLambdaSymbol { IsAsync: false, IsIterator: false, IsExpressionTreeLambda: false, IsGenericMethod: false } lambda ||
            lambda.ContainingType?.Arity > 0 && !target.AllowsGenericFunctionCaptures ||
            !types.TryType(function.DelegateType, false, out var storage) || !target.Allows(storage))
            return emitter.RejectOperand("lowered expression BoundFunctionExpression", syntax);

        foreach (var symbol in function.CapturedVariables)
        {
            var captured = Capture(symbol);
            if (captured?.Type is not { } type || !SupportsCapture(type, target))
                return emitter.RejectOperand("closure capture requires an immutable reference or supported primitive local or by-value parameter", syntax);
            if (!emitter.OperandValue(captured, null, false)) return false;
        }
        builder.BindFunction(function, lambda, syntax);
        return true;
    }

    private bool SupportsBinding(MethodSymbol method, BoundDelegateCreationExpression creation, EmissionCapabilities target)
    {
        var owner = method.ContainingType;
        if (method.IsGenericMethod && !target.AllowsGenericMethods || owner?.Arity > 0 && !target.AllowsGenericClassOwners)
            return false;
        if (!method.IsStatic && !(owner?.TypeKind == TypeKind.Interface && target.AllowsInterfaceDispatch) &&
            (owner?.IsReferenceType != true || !members.SupportsInstanceCall(method) ||
             creation.Receiver is BoundBaseExpression && (method.IsVirtual || method.IsOverride)))
            return false;
        if ((method.OriginalDefinition ?? method).DeclaringSyntaxReferences.IsEmpty &&
            !(target.AllowsImportedFunctionValues && method.IsStatic && !method.IsGenericMethod && owner is null))
            return false;
        return types.TryType(creation.DelegateType, false, out var storage) && target.Allows(storage);
    }

    internal bool Bind<T>(ref T emitter, BoundDelegateCreationExpression creation, SyntaxNode syntax) where T : LinearCallEmitter
    {
        var method = creation.Method;
        if (types.Capabilities is not { AllowsFunctionValues: true } target || method is null || !SupportsBinding(method, creation, target))
            return emitter.RejectOperand("function reference " + method?.ToDisplayString() + " in " + source.ToDisplayString(), syntax);
        if (!method.IsStatic)
        {
            if (method.ContainingType is not { } owner)
                return emitter.RejectOperand("instance function requires a containing type", syntax);
            if (!emitter.CallReceiver(creation.Receiver, owner, syntax)) return false;
        }
        builder.Add(new(LinearInstructionKind.FunctionBind, syntax, Method: method, Type: creation.DelegateType));
        return true;
    }

    internal bool Invoke<T>(ref T emitter, BoundInvocationExpression call, SyntaxNode syntax, bool boundary) where T : LinearCallEmitter
    {
        var target = types.Capabilities;
        var method = call.Method;
        var receiver = call.Receiver;
        if (target is { AllowsFunctionValues: true } && method.Name == "Invoke" && method.ContainingType?.TypeKind == TypeKind.Delegate &&
            receiver?.Type is NamedTypeSymbol function && CallableSignature.TryFunction(function, out var shape, target))
            return InvokeFunction(ref emitter, receiver, function, shape.ParameterCount, call.Arguments, syntax, boundary);

        if (target?.Allows(LinearInstructionKind.ConstrainedCall) == true &&
            method is { IsStatic: false, IsAbstract: true, IsGenericMethod: false, ContainingType.TypeKind: TypeKind.Interface } &&
            receiver?.Type is TypeParameterSymbol parameter)
            return Constrained(ref emitter, method, receiver, parameter, call.Arguments, target, syntax);

        var isStatic = method.IsStatic;
        if (call.ExtensionReceiver is not null ||
            !(isStatic && receiver is null or BoundTypeExpression ||
              method.MethodKind is MethodKind.Ordinary or MethodKind.PropertyGet or MethodKind.PropertySet or MethodKind.InitOnly or MethodKind.UserDefinedOperator &&
              members.SupportsInstanceCall(method)))
            return emitter.RejectOperand("invocation " + method.ToDisplayString(), syntax);
        if (!types.TrySignature(method, out var signature))
            return emitter.RejectOperand("only supported value signatures and unconstrained generics (Unit only as result): " + method.Name, syntax);
        if (target is not null && (!target.Allows(signature) || !members.SupportsTypeArguments(method)))
            return emitter.RejectOperand("target does not support call signature types", syntax);
        var arguments = LinearOperands.Indexed(call.Arguments);
        var parameters = method.Parameters;
        if (arguments.Count != parameters.Length)
            return emitter.RejectOperand("optional/expanded arguments", syntax);
        if (boundary && LinearOperands.NeedsSpill(method, receiver, arguments))
        {
            if (!Spill(ref emitter, isStatic ? null : receiver, parameters, arguments, syntax)) return false;
        }
        else
        {
            if (!isStatic)
            {
                if (method.ContainingType is not { } owner)
                    return emitter.RejectOperand("instance call requires a containing type", syntax);
                if (!emitter.CallReceiver(receiver, owner, syntax)) return false;
            }
            for (var i = 0; i < arguments.Count; i++)
            {
                var formal = parameters[i];
                if (formal.RefKind is RefKind.Ref or RefKind.Out)
                {
                    if (!emitter.CallReference(arguments[i])) return false;
                }
                else if (!emitter.OperandValue(arguments[i], formal.Type, boundary && isStatic && i == 0)) return false;
            }
        }
        builder.Emit(isStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(method, receiver), syntax, method: method);
        return true;
    }

    private bool InvokeFunction<T>(ref T emitter, BoundExpression receiver, NamedTypeSymbol function, int count,
        IEnumerable<BoundExpression> values, SyntaxNode syntax, bool boundary) where T : LinearCallEmitter
    {
        var arguments = LinearOperands.Indexed(values);
        if (arguments.Count != count) return emitter.RejectOperand("function argument count mismatch", syntax);
        if (!emitter.OperandValue(receiver, null, boundary)) return false;
        for (var i = 0; i < arguments.Count; i++)
            if (!emitter.OperandValue(arguments[i], null, false)) return false;
        builder.Add(new(LinearInstructionKind.FunctionInvoke, syntax, Type: function));
        return true;
    }

    private bool Constrained<T>(ref T emitter, MethodSymbol method, BoundExpression receiver, TypeParameterSymbol parameter,
        IEnumerable<BoundExpression> values, EmissionCapabilities target, SyntaxNode syntax) where T : LinearCallEmitter
    {
        var arguments = LinearOperands.Indexed(values);
        var parameters = method.Parameters;
        if (!types.TrySignature(method, out var signature) || !target.Allows(signature) || arguments.Count != parameters.Length)
            return emitter.RejectOperand("unsupported constrained instance signature", syntax);
        foreach (var formal in parameters)
            if (formal.RefKind != RefKind.None)
                return emitter.RejectOperand("unsupported constrained instance signature", syntax);
        if (!emitter.CallReference(receiver is BoundLocalAccess local ? new BoundAddressOfExpression(local) : receiver)) return false;
        for (var i = 0; i < arguments.Count; i++)
            if (!emitter.OperandValue(arguments[i], parameters[i].Type, false)) return false;
        var adapter = method is NativeSelfMethodSymbol projected ? projected.AdapterMethod : method;
        builder.Add(new(LinearInstructionKind.ConstrainedCall, syntax, Method: adapter, Type: parameter));
        return true;
    }

    private bool Spill<T>(ref T emitter, BoundExpression? receiver, ImmutableArray<ParameterSymbol> parameters,
        IReadOnlyList<BoundExpression> arguments, SyntaxNode syntax) where T : LinearCallEmitter
    {
        var offset = receiver is null ? 0 : 1;
        var slots = new int[arguments.Count + offset];
        if (receiver is not null)
        {
            if (receiver.Type is not { } input)
                return emitter.RejectOperand("spill requires a receiver type", syntax);
            if (!emitter.SpillArgument(receiver, input, out slots[0])) return false;
        }
        for (var i = 0; i < arguments.Count; i++)
            if (!emitter.SpillArgument(arguments[i], parameters[i].Type, out slots[i + offset])) return false;
        foreach (var slot in slots)
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, slot);
        return true;
    }
}
