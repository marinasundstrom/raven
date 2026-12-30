using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearPatternReceiver(LinearBodyTypes types, LinearBodyLocals locals, LinearBodyBuilder builder)
{
    // Structural unions have value semantics, but the native payload can use reference storage.
    internal bool UsesReferenceStorage(TypeSymbol input) =>
        input.IsReferenceType || input is StructuralUnionTypeSymbol && types.Capabilities?.AllowsImportedCompositionCalls == true;

    internal bool CanTest(TypeSymbol input, TypeSymbol declared) =>
        types.Capabilities is { } target && target.Allows(LinearInstructionKind.TypeTest) && UsesReferenceStorage(input) &&
        types.TryType(declared, false, out var storage) && target.Allows(storage);

    private EmissionCapabilities? SubjectTarget(TypeSymbol input, out EmissionType storage)
    {
        storage = default;
        return types.Capabilities is { } target && UsesReferenceStorage(input) && target.Allows(LinearInstructionKind.TypeTest) &&
            types.TryType(input, false, out storage) && target.Allows(storage) ? target : null;
    }

    internal bool TryCapture(TypeSymbol input, TypeSymbol declared, SyntaxNode syntax, int fail)
    {
        if (SubjectTarget(input, out var subject) is not { } target)
            return false;
        var reference = declared.IsReferenceType &&
            (declared.TypeKind != TypeKind.Delegate || target.AllowsFunctionValues) &&
            target.Allows(LinearInstructionKind.ReferenceConvert);
        if (!reference && (!(declared.IsValueType || declared is TypeParameterSymbol) ||
            !target.Allows(LinearInstructionKind.UnboxAny)))
            return false;
        if (!types.TryType(declared, false, out var storage) || !target.Allows(storage))
            return false;

        var conversion = reference ? LinearInstructionKind.ReferenceConvert : LinearInstructionKind.UnboxAny;
        Narrow(subject, declared, declared, conversion, syntax, fail);
        return true;
    }

    internal bool TryProperty(TypeSymbol input, TypeSymbol receiver, SyntaxNode syntax, int fail, out int slot)
    {
        slot = default;
        if (SubjectTarget(input, out var subject) is not { } target ||
            !(receiver.IsReferenceType || input is StructuralUnionTypeSymbol && receiver.IsValueType))
            return false;
        var conversion = receiver.IsValueType ? LinearInstructionKind.UnboxAny : LinearInstructionKind.ReferenceConvert;
        if (!target.Allows(conversion) || !types.TryType(receiver, false, out var storage) || !target.Allows(storage))
            return false;

        Narrow(subject, receiver, receiver, conversion, syntax, fail);
        slot = LinearOperands.Store(builder, locals, storage, syntax);
        return true;
    }

    internal string? Deconstruction(TypeSymbol input, TypeSymbol receiver, TypeSymbol? narrowed, SyntaxNode syntax, int fail)
    {
        if (SubjectTarget(input, out var subject) is { } target)
        {
            var conversion = receiver.IsValueType ? LinearInstructionKind.UnboxAny : LinearInstructionKind.ReferenceConvert;
            if (!target.Allows(conversion))
                return "unsupported deconstruction receiver conversion";
            Narrow(subject, narrowed ?? receiver, receiver, conversion, syntax, fail);
        }
        else if (!input.IsValueType || !CallableSignature.SameStorageType(input, receiver) ||
            narrowed is { } tested && !CallableSignature.SameStorageType(input, tested))
            return "unsupported deconstruction pattern receiver";
        return null;
    }

    // Consume the subject once. Only convert it on the successful branch.
    private void Narrow(EmissionType subject, TypeSymbol tested, TypeSymbol receiver, LinearInstructionKind conversion,
        SyntaxNode syntax, int fail)
    {
        var original = LinearOperands.Store(builder, locals, subject, syntax);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, original);
        builder.Add(new(LinearInstructionKind.TypeTest, syntax, Type: tested));
        builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, original);
        builder.Add(new(conversion, syntax, Type: receiver));
    }
}
