using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PatternEmission
{
    internal static void Match(ExpressionGenerator host, BoundPattern pattern, TypeSymbol input, Generator scope, IILocal? existing)
    {
        if (input is NamedTypeSymbol carrier && carrier.TryGetUnion() is not null &&
            UnionFacts.GetMemberProvider(carrier) is { } provider &&
            UnionProviderPatternEmission.TryEmit(host, pattern, carrier, provider, scope, existing))
            return;

        var il = host.ILGenerator;
        switch (pattern)
        {
            case BoundDiscardPattern:
                il.Emit(OpCodes.Pop);
                il.Emit(OpCodes.Ldc_I4_1);
                break;
            case BoundComparisonPattern comparison:
                ComparisonPatternEmission.Match(host, comparison, input, scope);
                break;
            case BoundRangePattern range:
                ComparisonPatternEmission.Range(host, range, input, scope);
                break;
            case BoundConstantPattern constant:
                ConstantPatternEmission.Match(host, constant, input, scope);
                break;
            case BoundUnionMemberPattern member:
                UnionPatternEmission.EmitMember(host, member, input, scope, existing);
                break;
            case BoundDeclarationPattern declaration:
                DeclarationPatternEmission.Emit(host, declaration, input, scope, existing);
                break;
            case BoundCasePattern variant:
                UnionPatternEmission.EmitCase(host, variant, input, scope, existing, null);
                break;
            case BoundGuardedPattern guarded:
                Guard(host, guarded, input, scope, existing);
                break;
            case BoundUnaryPattern { Kind: BoundUnaryPatternKind.Not } negated:
                Match(host, negated.Pattern, input, scope, existing);
                il.Emit(OpCodes.Ldc_I4_0);
                il.Emit(OpCodes.Ceq);
                break;
            case BoundBinaryPattern binary:
                Logical(host, binary, input, scope, existing);
                break;
            case BoundPositionalPattern positional:
                var type = positional.IsSequence ? input.GetNonNullableType() : input;
                if (!positional.IsSequence || !SequencePatternEmission.TryMatch(host, positional, type, scope))
                    TuplePatternEmission.Match(host, positional, type, scope, null);
                break;
            case BoundDeconstructPattern deconstruct:
                DeconstructPatternEmission.Match(host, deconstruct, input, scope, null);
                break;
            case BoundPropertyPattern property:
                PropertyPatternEmission.Match(host, property, input, scope, null);
                break;
            case BoundDictionaryPattern dictionary:
                DictionaryPatternEmission.Match(host, dictionary, input, scope, null);
                break;
            default:
                throw new InvalidOperationException($"Unexpected bound pattern type '{pattern.GetType().Name}'.");
        }
    }

    private static IILocal Save(ExpressionGenerator host, TypeSymbol input, IILocal? existing)
    {
        if (existing is not null)
        {
            host.ILGenerator.Emit(OpCodes.Pop);
            return existing;
        }

        var local = host.ILGenerator.DeclareLocal(host.ResolveClrType(input));
        host.ILGenerator.Emit(OpCodes.Stloc, local);
        return local;
    }

    private static void Guard(ExpressionGenerator host, BoundGuardedPattern guarded, TypeSymbol input, Generator scope, IILocal? existing)
    {
        var il = host.ILGenerator;
        var failed = il.DefineLabel();
        var done = il.DefineLabel();
        if (guarded.GuardPattern is { } test)
        {
            var subject = Save(host, input, existing);
            il.Emit(OpCodes.Ldloc, subject);
            BranchFalse(host, guarded.Pattern, input, scope, failed, subject);
            il.Emit(OpCodes.Ldloc, subject);
            Match(host, test, input, scope, subject);
        }
        else
        {
            BranchFalse(host, guarded.Pattern, input, scope, failed, existing);
            if (guarded.GuardExpression is { } condition)
                host.EmitExpression(condition);
            else
                il.Emit(OpCodes.Ldc_I4_1);
        }

        il.Emit(OpCodes.Br, done);
        il.MarkLabel(failed);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
    }

    private static void Logical(ExpressionGenerator host, BoundBinaryPattern binary, TypeSymbol input, Generator scope, IILocal? existing)
    {
        var il = host.ILGenerator;
        var subject = Save(host, input, existing);
        var skip = il.DefineLabel();
        var done = il.DefineLabel();
        il.Emit(OpCodes.Ldloc, subject);
        var and = binary.Kind == BoundPatternKind.And;
        if (and)
            BranchFalse(host, binary.Left, input, scope, skip, subject);
        else if (binary.Kind == BoundPatternKind.Or)
        {
            Match(host, binary.Left, input, scope, subject);
            il.Emit(OpCodes.Brtrue, skip);
        }
        else
            throw new InvalidOperationException($"Unexpected bound binary pattern kind '{binary.Kind}'.");

        il.Emit(OpCodes.Ldloc, subject);
        // Only a successful type test can narrow a collection on the right.
        if (and && binary.Left is BoundDeclarationPattern declaration &&
            binary.Right is BoundDictionaryPattern or BoundPositionalPattern { IsSequence: true } &&
            !SymbolEqualityComparer.Default.Equals(input, declaration.DeclaredType))
        {
            if (ExpressionGenerator.RequiresValueTypeHandling(input))
                il.Emit(OpCodes.Box, host.ResolveClrType(input));
            var target = host.ResolveClrType(declaration.DeclaredType);
            il.Emit(target.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, target);
            Match(host, binary.Right, declaration.DeclaredType, scope, null);
        }
        else
            Match(host, binary.Right, input, scope, subject);

        il.Emit(OpCodes.Br, done);
        il.MarkLabel(skip);
        il.Emit(and ? OpCodes.Ldc_I4_0 : OpCodes.Ldc_I4_1);
        il.MarkLabel(done);
    }

    internal static void BranchFalse(ExpressionGenerator host, BoundPattern pattern, TypeSymbol input, Generator scope,
        ILLabel failed, IILocal? existing)
    {
        var il = host.ILGenerator;
        if (pattern is BoundDiscardPattern)
        {
            il.Emit(OpCodes.Pop);
            return;
        }

        if (pattern is BoundDeclarationPattern declaration && input.TypeKind != TypeKind.Error && declaration.Type.TypeKind != TypeKind.Error)
        {
            var declared = declaration.Type;
            if (declared.TypeKind == TypeKind.Null)
            {
                ConstantPatternEmission.Null(host, input);
                il.Emit(OpCodes.Brfalse, failed);
                return;
            }

            // Exact non-nullable reference tests must still reject a runtime null.
            var actual = Generator.InstantiateType(host.ResolveClrType(input));
            if ((declared.IsNullable || actual.IsValueType) &&
                ExpressionGenerator.ClrTypesMatch(actual, Generator.InstantiateType(host.ResolveClrType(declared))))
            {
                PatternCaptureEmission.FromStack(host, declaration.Designator, scope);
                return;
            }
        }

        if (pattern is BoundCasePattern variant)
        {
            UnionPatternEmission.EmitCase(host, variant, input, scope, existing, failed);
            return;
        }

        // Union providers must expose their payload before we can test its tuple shape.
        if (pattern is BoundPositionalPattern { IsSequence: false } tuple && input.TryGetUnion() is null)
        {
            TuplePatternEmission.Match(host, tuple, input, scope, failed);
            return;
        }

        Match(host, pattern, input, scope, existing);
        il.Emit(OpCodes.Brfalse, failed);
    }
}
