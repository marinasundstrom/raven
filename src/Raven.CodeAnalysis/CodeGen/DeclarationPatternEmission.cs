using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class DeclarationPatternEmission
{
    internal static void Emit(ExpressionGenerator host, BoundDeclarationPattern pattern,
        TypeSymbol input, Generator scope, IILocal? existingLocal)
    {
        var type = pattern.DeclaredType;
        if (type.TypeKind == TypeKind.Null)
        {
            ConstantPatternEmission.Null(host, input);
            return;
        }

        if (input is NamedTypeSymbol carrier && input.TryGetUnion() is { } union &&
            UnionPatternEmission.TryEmitDeclaration(host, pattern, carrier, union.TypeKind, scope, existingLocal))
            return;

        var il = host.ILGenerator;
        var declared = host.ResolveClrType(type);
        var actual = input.TypeKind == TypeKind.Error ? null : host.ResolveClrType(input);
        var exact = actual is not null && PatternTypeFacts.ClrTypesMatch(
            Generator.InstantiateType(actual), Generator.InstantiateType(declared));
        // A T payload can carry null. Narrowing an annotated T? to T still tests for presence.
        if (exact && (type.IsNullable || actual is { IsValueType: true } ||
            !input.IsNullable && type is TypeParameterSymbol { ConstraintKind: TypeParameterConstraintKind.None }))
        {
            PatternCaptureEmission.FromStack(host, pattern.Designator, scope);
            il.Emit(OpCodes.Ldc_I4_1);
            return;
        }

        if (!exact)
        {
            if (actual is not null && PatternTypeFacts.RequiresValueTypeHandling(input))
                il.Emit(OpCodes.Box, actual);
            il.Emit(OpCodes.Isinst, declared);
        }

        // Test before assigning. A failed iteration must not clear an earlier capture.
        if (pattern.Designator is BoundDiscardDesignator)
        {
            if (exact && actual is { IsGenericParameter: true })
                il.Emit(OpCodes.Box, actual);
            il.Emit(OpCodes.Ldnull);
            il.Emit(OpCodes.Cgt_Un);
            return;
        }

        var success = il.DefineLabel();
        var done = il.DefineLabel();
        il.Emit(OpCodes.Dup);
        if (exact && actual is { IsGenericParameter: true })
            il.Emit(OpCodes.Box, actual);
        il.Emit(OpCodes.Brtrue, success);
        il.Emit(OpCodes.Pop);
        il.Emit(OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(success);
        if (!exact && (declared.IsValueType || declared.IsGenericParameter))
            il.Emit(OpCodes.Unbox_Any, declared);
        PatternCaptureEmission.FromStack(host, pattern.Designator, scope);
        il.Emit(OpCodes.Ldc_I4_1);
        il.MarkLabel(done);
    }
}
