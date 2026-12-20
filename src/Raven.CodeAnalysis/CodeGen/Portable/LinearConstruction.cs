using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearConstruction(LinearBodyTypes types, LinearBodyMembers members, LinearBodyBuilder builder)
{
    internal bool Tuple<T>(ref T emitter, BoundTupleExpression tuple, SyntaxNode syntax) where T : LinearOperandEmitter
    {
        var target = types.Capabilities;
        if (target is null || !target.Allows(LinearInstructionKind.NewTuple) ||
            tuple.Type is not { } tupleType || !types.TryType(tupleType, false, out var storage) || !target.Allows(storage))
        {
            return emitter.RejectOperand("lowered expression " + tuple.GetType().Name, syntax);
        }
        foreach (var element in tuple.Elements)
        {
            if (!emitter.OperandValue(element, null, false))
            {
                return false;
            }
        }
        builder.Add(new LinearInstruction(LinearInstructionKind.NewTuple, syntax, Type: tupleType));
        return true;
    }

    private static bool SupportsOwner(MethodSymbol method, EmissionCapabilities? target)
    {
        var owner = method.ContainingType;
        if (owner is null)
        {
            return false;
        }
        if (SourceTypePlan.TryCreate(owner, out var plan, target) && plan is { IsStatic: false })
        {
            return true;
        }
        if (target is null || !target.AllowsExternalConstructors ||
            !(method.DeclaredAccessibility == Accessibility.Public ||
                target.AllowsInternalExternalSymbols && method.DeclaredAccessibility == Accessibility.Internal))
        {
            return false;
        }
        return CallableSignature.IsExternalValue(owner, target.AllowsNestedExternalTypes, target.AllowsInternalExternalSymbols) ||
            CallableSignature.IsExternalReference(owner, target.AllowsNestedExternalTypes, target.AllowsInternalExternalSymbols);
    }

    private static string Unsupported(MethodSymbol method)
    {
        var detail = "constructor " + (method.ContainingType?.ToDisplayString() ?? "") + "." + method.ToDisplayString();
        foreach (var parameter in method.Parameters)
        {
            if (parameter.Type is NamedTypeSymbol { ContainingType: { } parent } nested)
            {
                return detail + " with nested parameter type " + parent.ToDisplayString() + "." + nested.MetadataName;
            }
        }
        return detail;
    }

    internal bool Create<T>(ref T emitter, BoundObjectCreationExpression creation, SyntaxNode syntax) where T : LinearOperandEmitter
    {
        var method = creation.Constructor;
        var target = types.Capabilities;
        if (creation.Initializer is not null || creation.Receiver is not null)
        {
            return emitter.RejectOperand(Unsupported(method), syntax);
        }
        if (method.OriginalDefinition?.UnderlyingSymbol is SynthesizedDefaultValueTypeConstructorSymbol)
        {
            if (creation.Type is not { } createdType || !types.TryType(createdType, false, out var storage) ||
                target is not null && (!target.Allows(storage) || !target.Allows(LinearInstructionKind.DefaultValue)))
            {
                return emitter.RejectOperand(Unsupported(method), syntax);
            }
            builder.Add(new LinearInstruction(LinearInstructionKind.DefaultValue, syntax, Type: createdType));
            return true;
        }
        if (!SupportsOwner(method, target) || !types.TrySignature(method, out var signature) ||
            !members.SupportsTypeArguments(method) || target is not null && !target.Allows(signature!))
        {
            return emitter.RejectOperand(Unsupported(method), syntax);
        }
        return Construct<T>(ref emitter, creation, syntax);
    }

    internal bool Construct<T>(ref T emitter, BoundObjectCreationExpression creation, SyntaxNode syntax) where T : LinearOperandEmitter
    {
        var arguments = LinearOperands.Indexed(creation.Arguments);
        var parameters = creation.Constructor.Parameters;
        if (arguments.Count != parameters.Length)
        {
            return emitter.RejectOperand("optional/expanded constructor arguments", syntax);
        }
        for (var i = 0; i < arguments.Count; i++)
        {
            if (!emitter.OperandValue(arguments[i], parameters[i].Type, false))
            {
                return false;
            }
        }
        builder.Add(new LinearInstruction(LinearInstructionKind.NewObject, syntax, Method: creation.Constructor));
        return true;
    }
}
