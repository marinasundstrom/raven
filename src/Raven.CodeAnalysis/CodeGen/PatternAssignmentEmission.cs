using System;
using System.Linq;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PatternAssignmentEmission
{
    internal static void Emit(ExpressionGenerator host, BoundPatternAssignmentExpression node)
    {
        var pattern = node.Pattern;

        if (pattern is null || !pattern.GetDesignators().Any())
        {
            var discardType = ValueTypeOf(node.Right.Type);

            if (discardType is null ||
                discardType.SpecialType is SpecialType.System_Void or SpecialType.System_Unit)
            {
                // Discarding a void/unit expression only needs side effects.
                // Materializing Unit.Value here leaves an unconsumed stack value.
                new ExpressionGenerator(host, node.Right, EmitContext.None).Emit2();
                return;
            }

            // Discarding a non-unit value still needs the produced value so we can pop it.
            host.EmitRequiredValue(node.Right);
            host.ILGenerator.Emit(OpCodes.Pop);
            return;
        }

        var valueType = ValueTypeOf(node.Right.Type) ?? ValueTypeOf(pattern.Type);

        if (valueType is null || valueType.TypeKind == TypeKind.Error)
        {
            host.EmitRequiredValue(node.Right);
            host.ILGenerator.Emit(OpCodes.Pop);
            return;
        }

        // Reuse an existing local RHS directly to avoid redundant stloc/ldloc temporaries.
        if (node.Right is BoundLocalAccess { Symbol: LocalSymbol rightLocal } &&
            host.GetLocal(rightLocal) is { } existingLocal)
        {
            Assign(host, pattern, existingLocal, valueType);
            return;
        }

        // Non-discard pattern assignment must materialize RHS for deconstruction/binding.
        host.EmitRequiredValue(node.Right);

        var valueLocal = host.ILGenerator.DeclareLocal(host.ResolveClrType(valueType));
        host.ILGenerator.Emit(OpCodes.Stloc, valueLocal);

        Assign(host, pattern, valueLocal, valueType);
    }

    internal static void Assign(ExpressionGenerator host, BoundPattern? pattern, IILocal valueLocal, TypeSymbol valueType)
    {
        if (pattern is null)
            return;

        switch (pattern)
        {
            case BoundPositionalPattern tuplePattern:
                if (!tuplePattern.IsSequence || !SequencePatternEmission.TryAssign(host, tuplePattern, valueType, valueLocal))
                    TuplePatternEmission.Assign(host, tuplePattern, valueLocal, valueType);
                break;

            case BoundDictionaryPattern dictionaryPattern:
                DictionaryPatternEmission.Assign(host, dictionaryPattern, valueLocal, valueType);
                break;

            case BoundPropertyPattern propertyPattern:
                PropertyPatternEmission.Assign(host, propertyPattern, valueLocal, valueType);
                break;

            case BoundDeconstructPattern deconstructPattern:
                DeconstructPatternEmission.Assign(host, deconstructPattern, valueLocal, valueType);
                break;

            case BoundDeclarationPattern declarationPattern:
                StoreDeclaration(host, declarationPattern, valueLocal, valueType);
                break;

            case BoundDiscardPattern:
                break;

            default:
                throw new NotSupportedException($"Unsupported pattern assignment: {pattern.GetType().Name}");
        }
    }

    private static void StoreDeclaration(ExpressionGenerator host, BoundDeclarationPattern declarationPattern, IILocal valueLocal, TypeSymbol valueType)
    {
        switch (declarationPattern.Designator)
        {
            case BoundSingleVariableDesignator single:
                Store(host, single.Local, valueLocal, valueType);
                break;

            case BoundDiscardDesignator:
                break;

            default:
                throw new NotSupportedException($"Unsupported declaration designator: {declarationPattern.Designator.GetType().Name}");
        }
    }

    internal static bool TryStore(ExpressionGenerator host, BoundPattern pattern, TypeSymbol sourceType)
    {
        var normalizedSource = ValueTypeOf(sourceType);
        if (normalizedSource is null || normalizedSource.TypeKind == TypeKind.Error)
            return false;

        if (pattern is BoundDiscardPattern)
        {
            host.ILGenerator.Emit(OpCodes.Pop);
            return true;
        }

        if (pattern is not BoundDeclarationPattern { Designator: BoundSingleVariableDesignator single })
            return false;

        if (host.MethodBodyGenerator.GetCapturedField(single.Local) is not null)
            return false;

        var localBuilder = host.GetLocal(single.Local);
        if (localBuilder is null)
            return false;

        var normalizedTarget = ValueTypeOf(single.Local.Type);
        if (normalizedTarget is null || normalizedTarget.TypeKind == TypeKind.Error)
            return false;

        if (!SymbolEqualityComparer.Default.Equals(normalizedSource, normalizedTarget))
            return false;

        if (single.Local.Type is { SpecialType: SpecialType.System_Object })
            return false;

        host.ILGenerator.Emit(OpCodes.Stloc, localBuilder);
        return true;
    }

    private static void Store(ExpressionGenerator host, LocalSymbol local, IILocal value, TypeSymbol source)
    {
        var body = host.MethodBodyGenerator;
        if (body.GetCapturedField(local) is { } capture)
        {
            body.EmitLoadCaptureOwner(capture);
            Load(host, value, source, local.Type);
            host.ILGenerator.Emit(OpCodes.Stfld, capture.Field);
        }
        else if (host.GetLocal(local) is { } slot)
        {
            Load(host, value, source, local.Type);
            host.ILGenerator.Emit(OpCodes.Stloc, slot);
        }
    }

    private static void Load(ExpressionGenerator host, IILocal value, TypeSymbol source, TypeSymbol? target)
    {
        var stored = SequenceConversionEmission.Load(host, value, source, target);
        if (stored is { IsValueType: true } && target is { SpecialType: SpecialType.System_Object })
            host.ILGenerator.Emit(OpCodes.Box, host.ResolveClrType(stored));
    }

    internal static TypeSymbol? ValueTypeOf(TypeSymbol? type) => type.UnwrapLiteralType() ?? type;
}
