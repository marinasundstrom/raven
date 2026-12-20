using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly record struct LinearUnionPattern(TypeSymbol PayloadType, int Slot)
{
    // Preserve the binder's selected overload for case and member patterns.
    internal static MethodSymbol? Extractor(TypeSymbol input, BoundPattern pattern) =>
        pattern switch
        {
            BoundCasePattern variant => variant.TryGetMethod,
            BoundUnionMemberPattern member => member.TryGetMethod,
            BoundDeclarationPattern declaration => FindExtractor(input, declaration.DeclaredType),
            _ => null
        };

    private static MethodSymbol? FindExtractor(TypeSymbol input, TypeSymbol declaredType)
    {
        if (input is not NamedTypeSymbol carrier || input.TryGetUnion() is null)
            return null;

        MethodSymbol? result = null;
        foreach (var symbol in carrier.GetMembers("TryGetValue"))
        {
            if (symbol is not MethodSymbol { IsStatic: false } method ||
                method.Parameters is not [{ RefKind: RefKind.Out } output] ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean ||
                !CallableSignature.SameStorageType(output.GetByRefElementType(), declaredType))
                continue;
            if (result is not null)
                return null;
            result = method;
        }
        return result;
    }

    internal static bool TryExtract(TypeSymbol input, BoundPattern pattern, LinearBodyTypes types, LinearBodyMembers members,
        LinearBodyLocals locals, LinearBodyBuilder builder, SyntaxNode syntax, int fail, out LinearUnionPattern payload)
    {
        payload = default;
        var target = types.Capabilities;
        if (target is null || Extractor(input, pattern) is not { } method ||
            !SymbolEqualityComparer.Default.Equals(input, method.ContainingType) ||
            method.ReturnType.SpecialType != SpecialType.System_Boolean ||
            method.Parameters is not [{ RefKind: RefKind.Out } output] || !members.SupportsInstanceCall(method))
            return false;

        var element = output.GetByRefElementType();
        if (!types.TryType(input, false, out var inputType) || !types.TryType(element, false, out var caseType) ||
            !target.Allows(inputType) || !target.Allows(caseType))
            return false;

        var receiver = LinearOperands.Store(builder, locals, inputType, syntax);
        var slot = locals.Reserve(caseType);
        builder.Emit(input.IsValueType ? LinearInstructionKind.LocalAddress : LinearInstructionKind.LoadLocal, syntax, receiver);
        builder.Emit(LinearInstructionKind.LocalAddress, syntax, slot);
        builder.Emit(LinearBodyMembers.InstanceCallKind(method), syntax, method: method);
        builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
        payload = new(element, slot);
        return true;
    }

    internal static PropertySymbol? CaseProperty(UnionCaseTypeSymbol variant, string parameterName)
    {
        PropertySymbol? result = null;
        foreach (var symbol in variant.GetMembers(UnionFacts.GetCasePropertyName(parameterName)))
        {
            if (symbol is not PropertySymbol property)
                continue;
            if (result is not null)
                return null;
            result = property;
        }
        return result;
    }

    internal TypeSymbol? LoadProperty(UnionCaseTypeSymbol variant, string parameterName, LinearBodyMembers members,
        LinearBodyBuilder builder, SyntaxNode syntax)
    {
        var property = CaseProperty(variant, parameterName);
        if (property?.GetMethod is not { } getter || !getter.Parameters.IsEmpty || !members.SupportsInstanceCall(getter))
            return null;
        builder.Emit(PayloadType.IsValueType ? LinearInstructionKind.LocalAddress : LinearInstructionKind.LoadLocal, syntax, Slot);
        builder.Emit(LinearBodyMembers.InstanceCallKind(getter), syntax, method: getter);
        return property.Type;
    }
}
