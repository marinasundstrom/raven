using System;
using System.Globalization;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.ValueConversionEmission;

namespace Raven.CodeAnalysis.CodeGen;

internal partial class ExpressionGenerator
{
    // ============================================
    // Entry points
    // ============================================

    private void EmitIsPatternExpression(BoundIsPatternExpression e, EmitContext context)
    {
        EmitExpression(e.Expression);

        var inputType =
            e.Expression.Type
            ?? Compilation.GetSpecialType(SpecialType.System_Object);

        if (inputType.TypeKind == TypeKind.Error)
            inputType = Compilation.GetSpecialType(SpecialType.System_Object);

        EmitPattern(e.Pattern, inputType, scope: null);
    }

    private void EmitMatchExpression(BoundMatchExpression matchExpression, EmitContext context)
    {
        var lowered = Lowerer.LowerExpression(MethodSymbol, matchExpression);
        if (lowered is BoundMatchExpression)
            throw new InvalidOperationException("BoundMatchExpression should be lowered before code generation.");

        EmitExpression(lowered, context);
    }

    // ============================================
    // Pattern emission (typed input)
    // ============================================

    private enum PatternInput
    {
        Typed = 0,
        Object = 1,
    }

    private PatternInput GetPatternInputRequirement(BoundPattern pattern)
    {
        switch (pattern)
        {
            case BoundGuardedPattern guardedPattern:
                {
                    var patternRequirement = GetPatternInputRequirement(guardedPattern.Pattern);
                    var guardRequirement = guardedPattern.GuardPattern is null
                        ? PatternInput.Typed
                        : GetPatternInputRequirement(guardedPattern.GuardPattern);
                    return (PatternInput)Math.Max((int)patternRequirement, (int)guardRequirement);
                }

            // constant patterns can be evaluated in typed form (for value-type scrutinees)
            case BoundConstantPattern:
                return PatternInput.Typed;

            case BoundComparisonPattern:
            case BoundRangePattern:
                return PatternInput.Typed;

            // combinations inherit the "worst" requirement
            case BoundUnaryPattern up:
                return GetPatternInputRequirement(up.Pattern);

            case BoundBinaryPattern bp:
                {
                    var l = GetPatternInputRequirement(bp.Left);
                    var r = GetPatternInputRequirement(bp.Right);
                    return (PatternInput)Math.Max((int)l, (int)r);
                }

            // These need object semantics in your implementation (isinst, ITuple, member lookup pipeline, etc.)
            case BoundDeclarationPattern:
            case BoundPositionalPattern:
            case BoundDictionaryPattern:
            case BoundDeconstructPattern:
            case BoundPropertyPattern:
            case BoundCasePattern:
            case BoundUnionMemberPattern:
                return PatternInput.Object;

            default:
                return PatternInput.Object;
        }
    }

    internal void EmitPattern(BoundPattern pattern, TypeSymbol inputType, Generator? scope = null, IILocal? scrutineeLocal2 = null)
    {
        scope ??= this;

        if (inputType is NamedTypeSymbol providerUnion && providerUnion.TryGetUnion() is not null &&
            UnionFacts.GetMemberProvider(providerUnion) is { } provider &&
            UnionProviderPatternEmission.TryEmit(this, pattern, providerUnion, provider, scope, scrutineeLocal2))
            return;

        static bool TypesMatch(TypeSymbol? left, TypeSymbol? right)
        {
            if (left is null || right is null)
                return false;

            if (SymbolEqualityComparer.Default.Equals(left, right))
                return true;

            var leftPlain = left.GetNonNullableType();
            var rightPlain = right.GetNonNullableType();
            if (SymbolEqualityComparer.Default.Equals(leftPlain, rightPlain))
                return true;

            var leftDefinition = left.OriginalDefinition ?? left;
            var rightDefinition = right.OriginalDefinition ?? right;
            return SymbolEqualityComparer.Default.Equals(leftDefinition, rightDefinition);
        }

        // Spill the scrutinee into a local of its current IL stack type (avoids forcing object boxing)
        IILocal SpillScrutineeToLocal(TypeSymbol curType)
        {
            var clr = ResolveClrType(curType);
            var loc = ILGenerator.DeclareLocal(clr);
            ILGenerator.Emit(OpCodes.Stloc, loc);
            return loc;
        }

        // Some patterns require an object reference on stack to work (isinst/ITuple/property pipeline, etc.)
        void EnsureObjectOnStack(ref TypeSymbol curType)
        {
            if (RequiresValueTypeHandling(curType) && curType.TypeKind != TypeKind.Error)
                ILGenerator.Emit(OpCodes.Box, ResolveClrType(curType));

            curType = Compilation.GetSpecialType(SpecialType.System_Object);
        }

        if (pattern is BoundComparisonPattern relational)
        {
            ComparisonPatternEmission.Match(this, relational, inputType, scope);
            return;
        }

        if (pattern is BoundGuardedPattern guardedPattern)
        {
            IILocal scrutineeLocal;
            if (scrutineeLocal2 is not null)
            {
                ILGenerator.Emit(OpCodes.Pop);
                scrutineeLocal = scrutineeLocal2;
            }
            else
            {
                scrutineeLocal = SpillScrutineeToLocal(inputType);
            }

            var labelFail = ILGenerator.DefineLabel();
            var labelDone = ILGenerator.DefineLabel();

            ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
            EmitPattern(guardedPattern.Pattern, inputType, scope, scrutineeLocal);
            ILGenerator.Emit(OpCodes.Brfalse, labelFail);

            if (guardedPattern.GuardPattern is not null)
            {
                ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
                EmitPattern(guardedPattern.GuardPattern, inputType, scope, scrutineeLocal);
            }
            else if (guardedPattern.GuardExpression is not null)
            {
                EmitExpression(guardedPattern.GuardExpression);
            }
            else
            {
                ILGenerator.Emit(OpCodes.Ldc_I4_1);
            }

            ILGenerator.Emit(OpCodes.Br, labelDone);

            ILGenerator.MarkLabel(labelFail);
            ILGenerator.Emit(OpCodes.Ldc_I4_0);

            ILGenerator.MarkLabel(labelDone);
            return;
        }

        if (pattern is BoundRangePattern rangePattern)
        {
            ComparisonPatternEmission.Range(this, rangePattern, inputType, scope);
            return;
        }

        if (pattern is BoundDiscardPattern)
        {
            ILGenerator.Emit(OpCodes.Pop);
            ILGenerator.Emit(OpCodes.Ldc_I4_1);
            return;
        }

        if (pattern is BoundConstantPattern constantPattern)
        {
            ConstantPatternEmission.Match(this, constantPattern, inputType, scope);
            return;
        }

        if (pattern is BoundUnionMemberPattern unionMemberPattern)
        {
            UnionPatternEmission.EmitMember(this, unionMemberPattern, inputType, scope, scrutineeLocal2);
            return;
        }

        if (pattern is BoundDeclarationPattern declarationPattern)
        {
            DeclarationPatternEmission.Emit(this, declarationPattern, inputType, scope, scrutineeLocal2);
            return;
        }

        if (pattern is BoundCasePattern casePattern)
        {
            var tryGetMethod = UnionPatternEmission.ResolveCase(this, casePattern, out var unionClrType, out var caseClrType);

            // Fast path: if the scrutinee is already the DU value type, avoid boxing/isinst/unbox.any.
            // This is the common case for matching directly over a DU-typed value.
            if (inputType.TypeKind != TypeKind.Error)
            {
                var inputClr = Generator.InstantiateType(ResolveClrType(inputType));
                if (unionClrType.IsValueType && ClrTypesMatch(inputClr, unionClrType))
                {
                    IILocal unionLocal2;
                    if (scrutineeLocal2 is not null)
                    {
                        unionLocal2 = scrutineeLocal2;
                        ILGenerator.Emit(OpCodes.Pop);
                    }
                    else
                    {
                        unionLocal2 = ILGenerator.DeclareLocal(unionClrType);
                        ILGenerator.Emit(OpCodes.Stloc, unionLocal2);
                    }
                    var caseLocal2 = ILGenerator.DeclareLocal(caseClrType);

                    var labelFail2 = ILGenerator.DefineLabel();
                    var labelDone2 = ILGenerator.DefineLabel();

                    ILGenerator.Emit(OpCodes.Ldloca, caseLocal2);
                    ILGenerator.Emit(OpCodes.Initobj, caseClrType);

                    ILGenerator.Emit(OpCodes.Ldloca, unionLocal2);
                    ILGenerator.Emit(OpCodes.Ldloca, caseLocal2);
                    ILGenerator.Emit(OpCodes.Call, tryGetMethod);
                    ILGenerator.Emit(OpCodes.Brfalse, labelFail2);

                    var parameterCount2 = Math.Min(
                        casePattern.CaseSymbol.ConstructorParameters.Length,
                        casePattern.Arguments.Length);

                    for (var i = 0; i < parameterCount2; i++)
                    {
                        var parameter = casePattern.CaseSymbol.ConstructorParameters[i];
                        var propertyName = UnionFacts.GetCasePropertyName(parameter.Name);

                        var propertySymbol = casePattern.CaseSymbol
                            .GetMembers(propertyName)
                            .OfType<PropertySymbol>()
                            .FirstOrDefault();

                        if (propertySymbol?.GetMethod is null)
                        {
                            ILGenerator.Emit(OpCodes.Br, labelFail2);
                            break;
                        }

                        ILGenerator.Emit(OpCodes.Ldloca, caseLocal2);
                        ILGenerator.Emit(OpCodes.Call, GetMethodInfo(propertySymbol.GetMethod));

                        // IMPORTANT: do not pre-box; nested patterns decide.
                        EmitPatternTestBranchFalse(casePattern.Arguments[i], propertySymbol.Type, scope, labelFail2, null);
                    }

                    PatternCaptureEmission.FromLocal(this, casePattern.Designator, caseLocal2, scope);
                    ILGenerator.Emit(OpCodes.Ldc_I4_1);
                    ILGenerator.Emit(OpCodes.Br, labelDone2);

                    ILGenerator.MarkLabel(labelFail2);
                    ILGenerator.Emit(OpCodes.Ldc_I4_0);

                    ILGenerator.MarkLabel(labelDone2);
                    return;
                }
            }

            // Boxed pipeline for case patterns uses Isinst => object input
            EnsureObjectOnStack(ref inputType);

            var unionLocal = scrutineeLocal2 ?? ILGenerator.DeclareLocal(unionClrType);
            var caseLocal = ILGenerator.DeclareLocal(caseClrType);

            var labelSuccess = ILGenerator.DefineLabel();
            var labelFail = ILGenerator.DefineLabel();
            var labelDone = ILGenerator.DefineLabel();

            ILGenerator.Emit(OpCodes.Isinst, unionClrType);
            ILGenerator.Emit(OpCodes.Dup);
            ILGenerator.Emit(OpCodes.Brtrue, labelSuccess);
            ILGenerator.Emit(OpCodes.Pop);
            ILGenerator.Emit(OpCodes.Ldc_I4_0);
            ILGenerator.Emit(OpCodes.Br, labelDone);

            ILGenerator.MarkLabel(labelSuccess);
            ILGenerator.Emit(unionClrType.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, unionClrType);
            ILGenerator.Emit(OpCodes.Stloc, unionLocal);

            ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
            ILGenerator.Emit(OpCodes.Initobj, caseClrType);

            ILGenerator.Emit(unionClrType.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, unionLocal);
            ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
            ILGenerator.Emit(OpCodes.Call, tryGetMethod);
            ILGenerator.Emit(OpCodes.Brfalse, labelFail);

            var parameterCount = Math.Min(
                casePattern.CaseSymbol.ConstructorParameters.Length,
                casePattern.Arguments.Length);

            for (var i = 0; i < parameterCount; i++)
            {
                var parameter = casePattern.CaseSymbol.ConstructorParameters[i];
                var propertyName = UnionFacts.GetCasePropertyName(parameter.Name);

                var propertySymbol = casePattern.CaseSymbol
                    .GetMembers(propertyName)
                    .OfType<PropertySymbol>()
                    .FirstOrDefault();

                if (propertySymbol?.GetMethod is null)
                {
                    ILGenerator.Emit(OpCodes.Br, labelFail);
                    break;
                }

                ILGenerator.Emit(caseClrType.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, caseLocal);
                ILGenerator.Emit(OpCodes.Call, GetMethodInfo(propertySymbol.GetMethod));

                // IMPORTANT: do not pre-box; nested patterns decide.
                EmitPatternTestBranchFalse(casePattern.Arguments[i], propertySymbol.Type, scope, labelFail, null);
            }

            PatternCaptureEmission.FromLocal(this, casePattern.Designator, caseLocal, scope);
            ILGenerator.Emit(OpCodes.Ldc_I4_1);
            ILGenerator.Emit(OpCodes.Br, labelDone);

            ILGenerator.MarkLabel(labelFail);
            ILGenerator.Emit(OpCodes.Ldc_I4_0);

            ILGenerator.MarkLabel(labelDone);
            return;
        }

        if (pattern is BoundUnaryPattern unaryPattern)
        {
            // Preserve scrutinee without forcing object boxing
            var scrutineeLocal = SpillScrutineeToLocal(inputType);

            ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
            EmitPattern(unaryPattern.Pattern, inputType, scope, scrutineeLocal2);

            if (unaryPattern.Kind == BoundUnaryPatternKind.Not)
            {
                ILGenerator.Emit(OpCodes.Ldc_I4_0);
                ILGenerator.Emit(OpCodes.Ceq);
                return;
            }

            throw new InvalidOperationException($"Unexpected bound unary pattern kind '{unaryPattern.Kind}'.");
        }

        if (pattern is BoundBinaryPattern binaryPattern)
        {
            var scrutineeLocal = SpillScrutineeToLocal(inputType);

            var labelFail = ILGenerator.DefineLabel();
            var labelDone = ILGenerator.DefineLabel();

            if (binaryPattern.Kind == BoundPatternKind.And)
            {
                ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
                EmitPattern(binaryPattern.Left, inputType, scope, scrutineeLocal2);
                ILGenerator.Emit(OpCodes.Brfalse, labelFail);

                var rightInput = EmitAndReceiver(binaryPattern, inputType, scrutineeLocal);
                EmitPattern(binaryPattern.Right, rightInput, scope, null);
                ILGenerator.Emit(OpCodes.Brfalse, labelFail);

                ILGenerator.Emit(OpCodes.Ldc_I4_1);
                ILGenerator.Emit(OpCodes.Br, labelDone);

                ILGenerator.MarkLabel(labelFail);
                ILGenerator.Emit(OpCodes.Ldc_I4_0);

                ILGenerator.MarkLabel(labelDone);
                return;
            }

            if (binaryPattern.Kind == BoundPatternKind.Or)
            {
                var labelTrue = ILGenerator.DefineLabel();

                ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
                EmitPattern(binaryPattern.Left, inputType, scope, scrutineeLocal2);
                ILGenerator.Emit(OpCodes.Brtrue, labelTrue);

                ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
                EmitPattern(binaryPattern.Right, inputType, scope, scrutineeLocal2);
                ILGenerator.Emit(OpCodes.Brtrue, labelTrue);

                ILGenerator.Emit(OpCodes.Ldc_I4_0);
                ILGenerator.Emit(OpCodes.Br, labelDone);

                ILGenerator.MarkLabel(labelTrue);
                ILGenerator.Emit(OpCodes.Ldc_I4_1);

                ILGenerator.MarkLabel(labelDone);
                return;
            }

            throw new InvalidOperationException($"Unexpected bound binary pattern kind '{binaryPattern.Kind}'.");
        }

        if (pattern is BoundPositionalPattern tuplePattern)
        {
            var isSequencePattern = tuplePattern.IsSequence;
            if (isSequencePattern)
                inputType = inputType.GetNonNullableType();

            var positionalInputType = tuplePattern.Type;
            var recoversSequenceTypeFromObject =
                isSequencePattern &&
                inputType.SpecialType == SpecialType.System_Object &&
                positionalInputType.TypeKind != TypeKind.Error &&
                !TypesMatch(inputType, positionalInputType) &&
                (positionalInputType.SpecialType == SpecialType.System_String ||
                    positionalInputType is ArrayTypeSymbol ||
                    SequenceCollectionMembers.Resolve(positionalInputType) is not null);

            if (recoversSequenceTypeFromObject)
            {
                var positionalClrType = ResolveClrType(positionalInputType);
                var labelHasInput = ILGenerator.DefineLabel();
                var labelRecovered = ILGenerator.DefineLabel();

                ILGenerator.Emit(OpCodes.Isinst, positionalClrType);
                ILGenerator.Emit(OpCodes.Dup);
                ILGenerator.Emit(OpCodes.Brtrue, labelHasInput);
                ILGenerator.Emit(OpCodes.Pop);
                ILGenerator.Emit(OpCodes.Ldc_I4_0);
                ILGenerator.Emit(OpCodes.Br, labelRecovered);

                ILGenerator.MarkLabel(labelHasInput);
                ILGenerator.Emit(
                    positionalClrType.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass,
                    positionalClrType);
                EmitPattern(tuplePattern, positionalInputType, scope, scrutineeLocal2);

                ILGenerator.MarkLabel(labelRecovered);
                return;
            }

            if (isSequencePattern && SequencePatternEmission.TryMatch(this, tuplePattern, inputType, scope))
                return;

            if (!isSequencePattern && TuplePatternEmission.TryMatch(this, tuplePattern, inputType, scope))
                return;

            IILocal? matchedInputLocal = null;
            if (tuplePattern.Designator is not null && inputType.TypeKind != TypeKind.Error)
            {
                matchedInputLocal = ILGenerator.DeclareLocal(ResolveClrType(inputType));
                ILGenerator.Emit(OpCodes.Stloc, matchedInputLocal);
                ILGenerator.Emit(OpCodes.Ldloc, matchedInputLocal);
            }

            if (tuplePattern.RestIndex >= 0)
            {
                ILGenerator.Emit(OpCodes.Pop);
                ILGenerator.Emit(OpCodes.Ldc_I4_0);
                return;
            }

            EnsureObjectOnStack(ref inputType);

            var tupleInterfaceType = Compilation.DotNetHostRuntime.ResolveRuntimeType("System.Runtime.CompilerServices.ITuple")
                ?? throw new InvalidOperationException("Unable to resolve runtime type for System.Runtime.CompilerServices.ITuple.");

            var lengthGetter = tupleInterfaceType.GetProperty("Length")?.GetMethod;
            var itemGetter = tupleInterfaceType.GetProperty("Item")?.GetMethod;

            if (lengthGetter is null || itemGetter is null)
                throw new NotSupportedException("System.Runtime.CompilerServices.ITuple is required to match tuple patterns.");

            var tupleLocal = ILGenerator.DeclareLocal(tupleInterfaceType);
            var labelFail = ILGenerator.DefineLabel();
            var labelDone = ILGenerator.DefineLabel();

            ILGenerator.Emit(OpCodes.Isinst, tupleInterfaceType);
            ILGenerator.Emit(OpCodes.Stloc, tupleLocal);
            ILGenerator.Emit(OpCodes.Ldloc, tupleLocal);
            ILGenerator.Emit(OpCodes.Brfalse, labelFail);

            ILGenerator.Emit(OpCodes.Ldloc, tupleLocal);
            ILGenerator.Emit(OpCodes.Callvirt, lengthGetter);
            ILGenerator.Emit(OpCodes.Ldc_I4, tuplePattern.Elements.Length);
            ILGenerator.Emit(OpCodes.Bne_Un, labelFail);

            for (var i = 0; i < tuplePattern.Elements.Length; i++)
            {
                ILGenerator.Emit(OpCodes.Ldloc, tupleLocal);
                ILGenerator.Emit(OpCodes.Ldc_I4, i);
                ILGenerator.Emit(OpCodes.Callvirt, itemGetter); // object

                EmitPattern(tuplePattern.Elements[i], Compilation.GetSpecialType(SpecialType.System_Object), scope, scrutineeLocal2);
                ILGenerator.Emit(OpCodes.Brfalse, labelFail);
            }

            if (matchedInputLocal is not null)
                PatternCaptureEmission.FromLocal(this, tuplePattern.Designator, matchedInputLocal, scope);

            ILGenerator.Emit(OpCodes.Ldc_I4_1);
            ILGenerator.Emit(OpCodes.Br, labelDone);

            ILGenerator.MarkLabel(labelFail);
            ILGenerator.Emit(OpCodes.Ldc_I4_0);

            ILGenerator.MarkLabel(labelDone);
            return;
        }

        if (pattern is BoundDeconstructPattern deconstructPattern)
        {
            DeconstructPatternEmission.Match(this, deconstructPattern, inputType, scope, null);
            return;
        }

        if (pattern is BoundPropertyPattern propertyPattern)
        {
            PropertyPatternEmission.Match(this, propertyPattern, inputType, scope, null);
            return;
        }

        if (pattern is BoundDictionaryPattern dictionaryPattern)
        {
            DictionaryPatternEmission.Match(this, dictionaryPattern, inputType, scope, null);
            return;
        }

        throw new InvalidOperationException($"Unexpected bound pattern type '{pattern.GetType().Name}'.");
    }

    internal void EmitPatternTestBranchFalse(
        BoundPattern pattern,
        TypeSymbol inputType,
        Generator scope,
        ILLabel labelFail,
        IILocal? scrutineeLocal2 = null)
    {
        // `_` is always true: consume the value and move on
        if (pattern is BoundDiscardPattern)
        {
            ILGenerator.Emit(OpCodes.Pop);
            return;
        }

        // Exact non-nullable reference tests must still reject a runtime null.
        if (pattern is BoundDeclarationPattern dp)
        {
            var declared = dp.Type;

            if (inputType.TypeKind != TypeKind.Error && declared.TypeKind != TypeKind.Error)
            {
                if (declared.TypeKind == TypeKind.Null)
                {
                    ConstantPatternEmission.Null(this, inputType);
                    ILGenerator.Emit(OpCodes.Brfalse, labelFail);
                    return;
                }

                var inputClr = Generator.InstantiateType(ResolveClrType(inputType));
                var declaredClr = Generator.InstantiateType(ResolveClrType(declared));

                if ((declared.IsNullable || inputClr.IsValueType) && ClrTypesMatch(inputClr, declaredClr))
                {
                    PatternCaptureEmission.FromStack(this, dp.Designator, scope);

                    return;
                }
            }
        }

        // Otherwise, do the normal bool test + fail branch
        EmitPattern(pattern, inputType, scope, scrutineeLocal2);
        ILGenerator.Emit(OpCodes.Brfalse, labelFail);
    }

    // The left side of a type-and-collection pattern already checked the runtime type.
    // Present the right side with that type, including for a base-class subject.
    private TypeSymbol EmitAndReceiver(BoundBinaryPattern pattern, TypeSymbol input, IILocal subject)
    {
        ILGenerator.Emit(OpCodes.Ldloc, subject);
        if (pattern.Left is not BoundDeclarationPattern declaration ||
            pattern.Right is not (BoundDictionaryPattern or BoundPositionalPattern { IsSequence: true }) ||
            SymbolEqualityComparer.Default.Equals(input, declaration.DeclaredType))
            return input;
        if (RequiresValueTypeHandling(input))
            ILGenerator.Emit(OpCodes.Box, ResolveClrType(input));
        var target = ResolveClrType(declaration.DeclaredType);
        ILGenerator.Emit(target.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, target);
        return declaration.DeclaredType;
    }

    // ============================================
    // Constant patterns (typed, avoid boxing)
    // ============================================

    internal void EmitLiteralInTargetType(object value, TypeSymbol targetType, TypeSymbol sourceType)
    {
        // Unwrap literal wrapper types
        if (targetType is LiteralTypeSymbol lt)
            targetType = lt.UnderlyingType;

        var litUnderlying = sourceType is LiteralTypeSymbol ls ? ls.UnderlyingType : sourceType;

        // Enums compare via underlying integral type
        if (targetType.TypeKind == TypeKind.Enum)
            targetType = ((NamedTypeSymbol)targetType).EnumUnderlyingType
                ?? Compilation.GetSpecialType(SpecialType.System_Int32);

        if (litUnderlying.TypeKind == TypeKind.Enum)
            litUnderlying = ((NamedTypeSymbol)litUnderlying).EnumUnderlyingType
                ?? Compilation.GetSpecialType(SpecialType.System_Int32);

        switch (targetType.SpecialType)
        {
            case SpecialType.System_Boolean:
                ILGenerator.Emit((bool)value ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0);
                return;

            case SpecialType.System_Char when Compilation.Options.UseGraphemeChar:
                EmitGraphemeLiteral(value.ToString()!);
                return;
            case SpecialType.System_Char:
                ILGenerator.Emit(OpCodes.Ldc_I4, value is System.Text.Rune scalar ? scalar.Value : (int)Convert.ToChar(value));
                return;

            case SpecialType.System_SByte:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToSByte(value));
                return;

            case SpecialType.System_Byte:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToByte(value));
                return;

            case SpecialType.System_Int16:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToInt16(value));
                return;

            case SpecialType.System_UInt16:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToUInt16(value));
                return;

            case SpecialType.System_Int32:
                ILGenerator.Emit(OpCodes.Ldc_I4, Convert.ToInt32(value));
                return;

            case SpecialType.System_UInt32:
                unchecked { ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToUInt32(value)); }
                return;

            case SpecialType.System_Int64:
                ILGenerator.Emit(OpCodes.Ldc_I8, Convert.ToInt64(value));
                return;

            case SpecialType.System_UInt64:
                unchecked { ILGenerator.Emit(OpCodes.Ldc_I8, (long)Convert.ToUInt64(value)); }
                return;

            case SpecialType.System_Single:
                ILGenerator.Emit(OpCodes.Ldc_R4, Convert.ToSingle(value, CultureInfo.InvariantCulture));
                return;

            case SpecialType.System_Double:
                ILGenerator.Emit(OpCodes.Ldc_R8, Convert.ToDouble(value, CultureInfo.InvariantCulture));
                return;

            case SpecialType.System_String:
                ILGenerator.Emit(OpCodes.Ldstr, (string)value);
                return;
        }

        // Fallback: boxed constant (caller must compare via Equals)
        EmitConstantAsObject(litUnderlying, value);
    }

    internal void EmitConstantAsObject(TypeSymbol sourceType, object value)
    {
        if (Compilation.Options.UseGraphemeChar && sourceType.SpecialType == SpecialType.System_Char)
        {
            EmitGraphemeLiteral(value.ToString()!);
            ILGenerator.Emit(OpCodes.Box, ResolveClrType(sourceType));
            return;
        }
        switch (value)
        {
            case string s:
                ILGenerator.Emit(OpCodes.Ldstr, s);
                return;

            case decimal number:
                EmitDecimalConstant(number);
                ILGenerator.Emit(OpCodes.Box, typeof(decimal));
                return;

            case System.Text.Rune scalar:
                ILGenerator.Emit(OpCodes.Ldc_I4, scalar.Value);
                ILGenerator.Emit(OpCodes.Box, ResolveClrType(sourceType));
                return;

            case char ch:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)ch);
                ILGenerator.Emit(OpCodes.Conv_U2);
                ILGenerator.Emit(OpCodes.Box, ResolveClrType(sourceType));
                return;

            case bool b:
                ILGenerator.Emit(b ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0);
                ILGenerator.Emit(OpCodes.Box, typeof(bool));
                return;

            default:
                EmitLiteral(value);
                if (sourceType.IsValueType)
                    ILGenerator.Emit(OpCodes.Box, ResolveClrType(sourceType));
                return;
        }
    }

    // ============================================
    // Unboxed DU fast path helpers
    // ============================================

    private bool TryEmitPatternTest_UnboxedValueTypeDU(
        BoundPattern pattern,
        Generator scope,
        IILocal unionLocal,
        Type unionClrType)
    {
        if (pattern is BoundCasePattern cp)
        {
            EmitCasePatternUnboxed(cp, scope, unionLocal, unionClrType, unionLocal);
            return true;
        }

        if (pattern is BoundConstantPattern constantPattern && IsNullConstantPattern(constantPattern))
        {
            EmitStructUnionHasNoValue(unionLocal, unionClrType);
            return true;
        }

        // Binder may insert a redundant declaration/type pattern when the scrutinee is already
        // statically known to be the DU type (especially for generics). Treat it as always-true
        // and perform the binding without boxing/isinst.
        if (pattern is BoundDeclarationPattern dp)
        {
            if (dp.Type.TypeKind == TypeKind.Null)
            {
                EmitStructUnionHasNoValue(unionLocal, unionClrType);
                return true;
            }

            var dpClr = ResolveClrType(dp.Type);
            dpClr = Generator.InstantiateType(dpClr);

            // Only handle exact DU type matches; anything else must fall back.
            if (dpClr != unionClrType)
                return false;

            PatternCaptureEmission.FromLocal(this, dp.Designator, unionLocal, scope);

            ILGenerator.Emit(OpCodes.Ldc_I4_1);
            return true;
        }

        if (pattern is BoundUnaryPattern up && up.Kind == BoundUnaryPatternKind.Not)
        {
            if (!TryEmitPatternTest_UnboxedValueTypeDU(up.Pattern, scope, unionLocal, unionClrType))
                return false;

            ILGenerator.Emit(OpCodes.Ldc_I4_0);
            ILGenerator.Emit(OpCodes.Ceq);
            return true;
        }

        if (pattern is BoundBinaryPattern bp)
        {
            if (bp.Kind == BoundPatternKind.And)
                return TryEmitAnd_UnboxedDU(bp.Left, bp.Right, scope, unionLocal, unionClrType);

            if (bp.Kind == BoundPatternKind.Or)
                return TryEmitOr_UnboxedDU(bp.Left, bp.Right, scope, unionLocal, unionClrType);

            return false;
        }

        return false;
    }

    private void EmitStructUnionHasNoValue(IILocal unionLocal, Type unionClrType)
    {
        EmitStructUnionHasValue(unionLocal, unionClrType);
        ILGenerator.Emit(OpCodes.Ldc_I4_0);
        ILGenerator.Emit(OpCodes.Ceq);
    }

    private void EmitStructUnionHasValue(IILocal unionLocal, Type unionClrType)
    {
        var getter = unionClrType.GetProperty("HasValue")?.GetGetMethod()
            ?? throw new InvalidOperationException($"Missing HasValue getter on union type '{unionClrType}'.");

        ILGenerator.Emit(OpCodes.Ldloca_S, unionLocal);
        ILGenerator.Emit(OpCodes.Call, getter);
    }

    internal static bool IsNullConstantPattern(BoundConstantPattern pattern)
        => pattern.LiteralType is null &&
           (pattern.Expression is null && pattern.ConstantValue is null ||
            pattern.Expression is not null && IsNullConstantExpression(pattern.Expression));

    private static bool IsNullConstantExpression(BoundExpression expression)
        => expression is BoundTypeExpression { Type: NullTypeSymbol }
            or BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral };

    private bool TryEmitAnd_UnboxedDU(
        BoundPattern left,
        BoundPattern right,
        Generator scope,
        IILocal unionLocal,
        Type unionClrType)
    {
        if (!IsUnboxedDUCompatible(left) || !IsUnboxedDUCompatible(right))
            return false;

        var labelFail = ILGenerator.DefineLabel();
        var labelDone = ILGenerator.DefineLabel();

        TryEmitPatternTest_UnboxedValueTypeDU(left, scope, unionLocal, unionClrType);
        ILGenerator.Emit(OpCodes.Brfalse, labelFail);

        TryEmitPatternTest_UnboxedValueTypeDU(right, scope, unionLocal, unionClrType);
        ILGenerator.Emit(OpCodes.Brfalse, labelFail);

        ILGenerator.Emit(OpCodes.Ldc_I4_1);
        ILGenerator.Emit(OpCodes.Br, labelDone);

        ILGenerator.MarkLabel(labelFail);
        ILGenerator.Emit(OpCodes.Ldc_I4_0);

        ILGenerator.MarkLabel(labelDone);
        return true;
    }

    private bool TryEmitOr_UnboxedDU(
        BoundPattern left,
        BoundPattern right,
        Generator scope,
        IILocal unionLocal,
        Type unionClrType)
    {
        if (!IsUnboxedDUCompatible(left) || !IsUnboxedDUCompatible(right))
            return false;

        var labelTrue = ILGenerator.DefineLabel();
        var labelDone = ILGenerator.DefineLabel();

        TryEmitPatternTest_UnboxedValueTypeDU(left, scope, unionLocal, unionClrType);
        ILGenerator.Emit(OpCodes.Brtrue, labelTrue);

        TryEmitPatternTest_UnboxedValueTypeDU(right, scope, unionLocal, unionClrType);
        ILGenerator.Emit(OpCodes.Brtrue, labelTrue);

        ILGenerator.Emit(OpCodes.Ldc_I4_0);
        ILGenerator.Emit(OpCodes.Br, labelDone);

        ILGenerator.MarkLabel(labelTrue);
        ILGenerator.Emit(OpCodes.Ldc_I4_1);

        ILGenerator.MarkLabel(labelDone);
        return true;
    }

    private static bool IsUnboxedDUCompatible(BoundPattern pattern)
    {
        if (pattern is BoundCasePattern)
            return true;

        if (pattern is BoundUnaryPattern up && up.Kind == BoundUnaryPatternKind.Not)
            return IsUnboxedDUCompatible(up.Pattern);

        if (pattern is BoundBinaryPattern bp &&
            (bp.Kind == BoundPatternKind.And || bp.Kind == BoundPatternKind.Or))
            return IsUnboxedDUCompatible(bp.Left) && IsUnboxedDUCompatible(bp.Right);

        return false;
    }

    private void EmitCasePatternUnboxed(
        BoundCasePattern casePattern,
        Generator scope,
        IILocal unionLocal,
        Type unionClrType,
        IILocal? local)
    {
        var tryGetMethod = UnionPatternEmission.ResolveCase(this, casePattern, out _, out var caseClrType);
        var caseLocal = local ?? ILGenerator.DeclareLocal(caseClrType);

        var labelFail = ILGenerator.DefineLabel();
        var labelDone = ILGenerator.DefineLabel();

        ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
        ILGenerator.Emit(OpCodes.Initobj, caseClrType);

        ILGenerator.Emit(OpCodes.Ldloca, unionLocal);
        ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
        ILGenerator.Emit(OpCodes.Call, tryGetMethod);
        ILGenerator.Emit(OpCodes.Brfalse, labelFail);

        var parameterCount = Math.Min(
            casePattern.CaseSymbol.ConstructorParameters.Length,
            casePattern.Arguments.Length);

        for (var i = 0; i < parameterCount; i++)
        {
            var parameter = casePattern.CaseSymbol.ConstructorParameters[i];
            var propertyName = UnionFacts.GetCasePropertyName(parameter.Name);

            var propertySymbol = casePattern.CaseSymbol
                .GetMembers(propertyName)
                .OfType<PropertySymbol>()
                .FirstOrDefault();

            if (propertySymbol?.GetMethod is null)
            {
                ILGenerator.Emit(OpCodes.Br, labelFail);
                break;
            }

            ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
            ILGenerator.Emit(OpCodes.Call, GetMethodInfo(propertySymbol.GetMethod));

            // Use helper to avoid unnecessary branching for trivially-true patterns.
            EmitPatternTestBranchFalse(casePattern.Arguments[i], propertySymbol.Type, scope, labelFail, null);
        }

        ILGenerator.Emit(OpCodes.Ldc_I4_1);
        ILGenerator.Emit(OpCodes.Br, labelDone);

        ILGenerator.MarkLabel(labelFail);
        ILGenerator.Emit(OpCodes.Ldc_I4_0);

        ILGenerator.MarkLabel(labelDone);
    }

    // ============================================
    // Misc helpers (existing in your project)
    // ============================================

    private static bool IsUnionValueType(TypeSymbol type)
    {
        if (type is not NamedTypeSymbol named)
            return false;

        if (!named.IsValueType)
            return false;

        // Constructed generic DU instances may not carry DU metadata directly.
        if (named.TryGetUnion() is not null)
            return true;

        var def = named.OriginalDefinition;
        return def is not null && def.TryGetUnion() is not null;
    }

    internal static bool RequiresValueTypeHandling(TypeSymbol typeSymbol)
    {
        // An annotated generic parameter still has the runtime representation of
        // that parameter; T? on an unconstrained T is not a reference-type slot.
        if (typeSymbol.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType)
            typeSymbol = typeSymbol.GetNonNullableType();

        return typeSymbol.IsValueType || typeSymbol is TypeParameterSymbol { IsReferenceType: false };
    }

    internal static bool ClrTypesMatch(Type? left, Type? right)
    {
        if (ReferenceEquals(left, right))
            return true;

        if (left is null || right is null)
            return false;

        if (left == right)
            return true;

        if (left.IsArray || right.IsArray)
        {
            if (!RuntimeMethodSignature.SameArrayShape(left, right))
                return false;
            return ClrTypesMatch(left.GetElementType(), right.GetElementType());
        }

        if (left.IsByRef || right.IsByRef)
        {
            if (!left.IsByRef || !right.IsByRef)
                return false;
            return ClrTypesMatch(left.GetElementType(), right.GetElementType());
        }

        if (left.IsPointer || right.IsPointer)
        {
            if (!left.IsPointer || !right.IsPointer)
                return false;
            return ClrTypesMatch(left.GetElementType(), right.GetElementType());
        }

        if (left.IsGenericType || right.IsGenericType)
        {
            if (!left.IsGenericType || !right.IsGenericType)
                return false;

            var leftDefinition = left.GetGenericTypeDefinition();
            var rightDefinition = right.GetGenericTypeDefinition();
            if (!ReferenceEquals(leftDefinition, rightDefinition) && leftDefinition != rightDefinition)
                return false;

            var leftArgs = left.GetGenericArguments();
            var rightArgs = right.GetGenericArguments();
            if (leftArgs.Length != rightArgs.Length)
                return false;

            for (var i = 0; i < leftArgs.Length; i++)
            {
                if (!ClrTypesMatch(leftArgs[i], rightArgs[i]))
                    return false;
            }

            return true;
        }

        if (left.IsGenericParameter || right.IsGenericParameter)
        {
            if (!left.IsGenericParameter || !right.IsGenericParameter)
                return false;
            return left.GenericParameterPosition == right.GenericParameterPosition &&
                   string.Equals(left.Name, right.Name, StringComparison.Ordinal);
        }

        return string.Equals(left.FullName, right.FullName, StringComparison.Ordinal) &&
               Equals(left.Assembly, right.Assembly);
    }

    // Helpers

    private void EmitDefaultValue(TypeSymbol type, EmitContext context)
    {
        if (type is PointerTypeSymbol)
        {
            EmitDefaultValue(type);
            return;
        }

        if (type.TypeKind == TypeKind.Error)
        {
            ILGenerator.Emit(OpCodes.Ldnull);
            return;
        }

        var clr = ResolveClrType(type);

        if (!clr.IsValueType)
        {
            ILGenerator.Emit(OpCodes.Ldnull);
            return;
        }

        var tmp = ILGenerator.DeclareLocal(clr);
        ILGenerator.Emit(OpCodes.Ldloca_S, tmp);
        ILGenerator.Emit(OpCodes.Initobj, clr);
        ILGenerator.Emit(OpCodes.Ldloc, tmp);
    }

    internal void EmitProjectedCharacterCompare(TypeSymbol type)
    {
        var clr = Generator.InstantiateType(ResolveClrType(type));

        var rightLocal = ILGenerator.DeclareLocal(clr);
        ILGenerator.Emit(OpCodes.Stloc, rightLocal); // pop right

        var leftLocal = ILGenerator.DeclareLocal(clr);
        ILGenerator.Emit(OpCodes.Stloc, leftLocal); // pop left

        var comparerType = typeof(System.Collections.Generic.Comparer<>).MakeGenericType(clr);
        MethodInfo defaultGetter;
        MethodInfo compareMethod;
        try
        {
            defaultGetter = comparerType.GetProperty("Default")!.GetGetMethod()!;
            compareMethod = comparerType.GetMethod("Compare", new[] { clr, clr })!;
        }
        catch (NotSupportedException)
        {
            // Source types are still being emitted. Map definition members rather
            // than reflecting over a TypeBuilderInstantiation.
            var definition = typeof(System.Collections.Generic.Comparer<>);
            defaultGetter = TypeBuilder.GetMethod(comparerType, definition.GetProperty("Default")!.GetGetMethod()!);
            compareMethod = TypeBuilder.GetMethod(comparerType, definition.GetMethod("Compare")!);
        }

        ILGenerator.Emit(OpCodes.Call, defaultGetter);
        ILGenerator.Emit(OpCodes.Ldloc, leftLocal);
        ILGenerator.Emit(OpCodes.Ldloc, rightLocal);
        ILGenerator.Emit(OpCodes.Callvirt, compareMethod); // int
    }

    private bool TryEmitPatternBranchFalse_UnboxedValueTypeDU(
        BoundPattern pattern,
        Generator scope,
        IILocal unionLocal,
        Type unionClrType,
        ILLabel labelFail)
    {
        if (pattern is BoundCasePattern cp)
        {
            EmitCasePatternUnboxed_BranchFalse(cp, scope, unionLocal, unionClrType, labelFail);
            return true;
        }

        if (pattern is BoundConstantPattern constantPattern && IsNullConstantPattern(constantPattern))
        {
            EmitStructUnionHasValue(unionLocal, unionClrType);
            ILGenerator.Emit(OpCodes.Brtrue, labelFail);
            return true;
        }

        // Treat redundant declaration/type pattern over DU as always-true and just bind.
        if (pattern is BoundDeclarationPattern dp)
        {
            if (dp.Type.TypeKind == TypeKind.Null)
            {
                EmitStructUnionHasValue(unionLocal, unionClrType);
                ILGenerator.Emit(OpCodes.Brtrue, labelFail);
                return true;
            }

            var dpClr = ResolveClrType(dp.Type);
            dpClr = Generator.InstantiateType(dpClr);

            if (!ClrTypesMatch(dpClr, unionClrType))
                return false;

            PatternCaptureEmission.FromLocal(this, dp.Designator, unionLocal, scope);

            return true;
        }

        if (pattern is BoundUnaryPattern up && up.Kind == BoundUnaryPatternKind.Not)
        {
            // NOT succeeds when inner fails.
            var labelInnerFailed = ILGenerator.DefineLabel();

            if (!TryEmitPatternBranchFalse_UnboxedValueTypeDU(up.Pattern, scope, unionLocal, unionClrType, labelInnerFailed))
                return false;

            // Inner succeeded => NOT fails.
            ILGenerator.Emit(OpCodes.Br, labelFail);

            // Inner failed => NOT succeeds.
            ILGenerator.MarkLabel(labelInnerFailed);
            return true;
        }

        if (pattern is BoundBinaryPattern bp)
        {
            if (bp.Kind == BoundPatternKind.And)
            {
                if (!IsUnboxedDUCompatible(bp.Left) || !IsUnboxedDUCompatible(bp.Right))
                    return false;

                TryEmitPatternBranchFalse_UnboxedValueTypeDU(bp.Left, scope, unionLocal, unionClrType, labelFail);
                TryEmitPatternBranchFalse_UnboxedValueTypeDU(bp.Right, scope, unionLocal, unionClrType, labelFail);
                return true;
            }

            if (bp.Kind == BoundPatternKind.Or)
            {
                if (!IsUnboxedDUCompatible(bp.Left) || !IsUnboxedDUCompatible(bp.Right))
                    return false;

                var labelTryRight = ILGenerator.DefineLabel();
                var labelSuccess = ILGenerator.DefineLabel();

                // If left fails, try right.
                TryEmitPatternBranchFalse_UnboxedValueTypeDU(bp.Left, scope, unionLocal, unionClrType, labelTryRight);

                // Left succeeded => success.
                ILGenerator.Emit(OpCodes.Br, labelSuccess);

                ILGenerator.MarkLabel(labelTryRight);
                TryEmitPatternBranchFalse_UnboxedValueTypeDU(bp.Right, scope, unionLocal, unionClrType, labelFail);

                ILGenerator.MarkLabel(labelSuccess);
                return true;
            }
        }

        return false;
    }

    private void EmitCasePatternUnboxed_BranchFalse(
        BoundCasePattern casePattern,
        Generator scope,
        IILocal unionLocal,
        Type unionClrType,
        ILLabel labelFail)
    {
        var tryGetMethod = UnionPatternEmission.ResolveCase(this, casePattern, out _, out var caseClrType);
        var caseLocal = ILGenerator.DeclareLocal(caseClrType);

        ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
        ILGenerator.Emit(OpCodes.Initobj, caseClrType);

        ILGenerator.Emit(OpCodes.Ldloca, unionLocal);
        ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
        ILGenerator.Emit(OpCodes.Call, tryGetMethod);
        ILGenerator.Emit(OpCodes.Brfalse, labelFail);

        var parameterCount = Math.Min(
            casePattern.CaseSymbol.ConstructorParameters.Length,
            casePattern.Arguments.Length);

        for (var i = 0; i < parameterCount; i++)
        {
            var parameter = casePattern.CaseSymbol.ConstructorParameters[i];
            var propertyName = UnionFacts.GetCasePropertyName(parameter.Name);

            var propertySymbol = casePattern.CaseSymbol
                .GetMembers(propertyName)
                .OfType<PropertySymbol>()
                .FirstOrDefault();

            if (propertySymbol?.GetMethod is null)
            {
                ILGenerator.Emit(OpCodes.Br, labelFail);
                break;
            }

            ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
            ILGenerator.Emit(OpCodes.Call, GetMethodInfo(propertySymbol.GetMethod));

            EmitPatternBranchFalse(casePattern.Arguments[i], propertySymbol.Type, scope, labelFail, null);
        }

        PatternCaptureEmission.FromLocal(this, casePattern.Designator, caseLocal, scope);
    }

    // Preferred match-arm pattern emission: branch to labelFail when pattern does NOT match.
    // On success, fall through. Does NOT materialize a boolean result.
    private void EmitPatternBranchFalse(
        BoundPattern pattern,
        TypeSymbol inputType,
        Generator? scope,
        ILLabel labelFail,
        IILocal? scrutineeLocal2 = null)
    {
        scope ??= this;

        // Some patterns require object semantics. Keep the same boxing rule as EmitPattern.
        void EnsureObjectOnStack(ref TypeSymbol curType)
        {
            if (RequiresValueTypeHandling(curType) && curType.TypeKind != TypeKind.Error)
                ILGenerator.Emit(OpCodes.Box, ResolveClrType(curType));

            curType = Compilation.GetSpecialType(SpecialType.System_Object);
        }

        // `_` always matches: just consume scrutinee.
        if (pattern is BoundDiscardPattern)
        {
            ILGenerator.Emit(OpCodes.Pop);
            return;
        }

        // Constant and comparison patterns already produce a boolean efficiently.
        // We keep their existing implementation but immediately branch on false.
        if (pattern is BoundConstantPattern cp)
        {
            ConstantPatternEmission.Match(this, cp, inputType, scope);
            ILGenerator.Emit(OpCodes.Brfalse, labelFail);
            return;
        }

        if (pattern is BoundComparisonPattern rp)
        {
            ComparisonPatternEmission.Match(this, rp, inputType, scope);
            ILGenerator.Emit(OpCodes.Brfalse, labelFail);
            return;
        }

        if (pattern is BoundRangePattern rpRange)
        {
            ComparisonPatternEmission.Range(this, rpRange, inputType, scope);
            ILGenerator.Emit(OpCodes.Brfalse, labelFail);
            return;
        }

        if (pattern is BoundDeconstructPattern deconstructPattern)
        {
            DeconstructPatternEmission.Match(this, deconstructPattern, inputType, scope, labelFail);
            return;
        }

        if (pattern is BoundPropertyPattern propertyPattern)
        {
            PropertyPatternEmission.Match(this, propertyPattern, inputType, scope, labelFail);
            return;
        }

        if (pattern is BoundDictionaryPattern dictionaryPattern)
        {
            DictionaryPatternEmission.Match(this, dictionaryPattern, inputType, scope, labelFail);
            return;
        }

        // Declaration/capture pattern: if the scrutinee is already exactly the declared type,
        // it cannot fail. Perform binding and fall through.
        if (pattern is BoundDeclarationPattern dp)
        {
            var declared = dp.Type;

            if (inputType.TypeKind != TypeKind.Error && declared.TypeKind != TypeKind.Error)
            {
                var inputClr = Generator.InstantiateType(ResolveClrType(inputType));
                var declaredClr = Generator.InstantiateType(ResolveClrType(declared));

                if (inputClr == declaredClr)
                {
                    PatternCaptureEmission.FromStack(this, dp.Designator, scope);

                    return;
                }
            }

            // General case: fall back to existing bool-producing implementation.
            EmitPattern(dp, inputType, scope, scrutineeLocal2);
            ILGenerator.Emit(OpCodes.Brfalse, labelFail);
            return;
        }

        // Case patterns: implement branching form for both unboxed DU value-type fast path and boxed pipeline.
        if (pattern is BoundCasePattern casePattern)
        {
            var tryGetMethod = UnionPatternEmission.ResolveCase(this, casePattern, out var unionClrType, out var caseClrType);

            // Unboxed DU value-type fast path (scrutinee is already DU value type)
            if (inputType.TypeKind != TypeKind.Error)
            {
                var inputClr = Generator.InstantiateType(ResolveClrType(inputType));
                if (unionClrType.IsValueType && ClrTypesMatch(inputClr, unionClrType))
                {
                    IILocal unionLocal2;
                    if (scrutineeLocal2 is not null)
                    {
                        unionLocal2 = scrutineeLocal2;
                        ILGenerator.Emit(OpCodes.Pop);
                    }
                    else
                    {
                        unionLocal2 = ILGenerator.DeclareLocal(unionClrType);
                        ILGenerator.Emit(OpCodes.Stloc, unionLocal2);
                    }
                    var caseLocal2 = ILGenerator.DeclareLocal(caseClrType);

                    ILGenerator.Emit(OpCodes.Ldloca, caseLocal2);
                    ILGenerator.Emit(OpCodes.Initobj, caseClrType);

                    ILGenerator.Emit(OpCodes.Ldloca, unionLocal2);
                    ILGenerator.Emit(OpCodes.Ldloca, caseLocal2);
                    ILGenerator.Emit(OpCodes.Call, tryGetMethod);
                    ILGenerator.Emit(OpCodes.Brfalse, labelFail);

                    var parameterCount2 = Math.Min(
                        casePattern.CaseSymbol.ConstructorParameters.Length,
                        casePattern.Arguments.Length);

                    for (var i = 0; i < parameterCount2; i++)
                    {
                        var parameter = casePattern.CaseSymbol.ConstructorParameters[i];
                        var propertyName = UnionFacts.GetCasePropertyName(parameter.Name);

                        var propertySymbol = casePattern.CaseSymbol
                            .GetMembers(propertyName)
                            .OfType<PropertySymbol>()
                            .FirstOrDefault();

                        if (propertySymbol?.GetMethod is null)
                        {
                            ILGenerator.Emit(OpCodes.Br, labelFail);
                            break;
                        }

                        ILGenerator.Emit(OpCodes.Ldloca, caseLocal2);
                        ILGenerator.Emit(OpCodes.Call, GetMethodInfo(propertySymbol.GetMethod));

                        // Branching nested pattern test.
                        EmitPatternBranchFalse(casePattern.Arguments[i], propertySymbol.Type, scope, labelFail, null);
                    }

                    return;
                }
            }

            // Boxed pipeline: needs object semantics for the union type-test.
            EnsureObjectOnStack(ref inputType);

            var unionLocal = scrutineeLocal2 ?? ILGenerator.DeclareLocal(unionClrType);
            var caseLocal = ILGenerator.DeclareLocal(caseClrType);

            // isinst unionClrType
            var labelHasUnion = ILGenerator.DefineLabel();
            ILGenerator.Emit(OpCodes.Isinst, unionClrType);
            ILGenerator.Emit(OpCodes.Dup);
            ILGenerator.Emit(OpCodes.Brtrue, labelHasUnion);
            ILGenerator.Emit(OpCodes.Pop);
            ILGenerator.Emit(OpCodes.Br, labelFail);

            ILGenerator.MarkLabel(labelHasUnion);
            ILGenerator.Emit(unionClrType.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, unionClrType);
            ILGenerator.Emit(OpCodes.Stloc, unionLocal);

            ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
            ILGenerator.Emit(OpCodes.Initobj, caseClrType);

            ILGenerator.Emit(unionClrType.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, unionLocal);
            ILGenerator.Emit(OpCodes.Ldloca, caseLocal);
            ILGenerator.Emit(OpCodes.Call, tryGetMethod);
            ILGenerator.Emit(OpCodes.Brfalse, labelFail);

            var parameterCount = Math.Min(
                casePattern.CaseSymbol.ConstructorParameters.Length,
                casePattern.Arguments.Length);

            for (var i = 0; i < parameterCount; i++)
            {
                var parameter = casePattern.CaseSymbol.ConstructorParameters[i];
                var propertyName = UnionFacts.GetCasePropertyName(parameter.Name);

                var propertySymbol = casePattern.CaseSymbol
                    .GetMembers(propertyName)
                    .OfType<PropertySymbol>()
                    .FirstOrDefault();

                if (propertySymbol?.GetMethod is null)
                {
                    ILGenerator.Emit(OpCodes.Br, labelFail);
                    break;
                }

                ILGenerator.Emit(caseClrType.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, caseLocal);
                ILGenerator.Emit(OpCodes.Call, GetMethodInfo(propertySymbol.GetMethod));

                EmitPatternBranchFalse(casePattern.Arguments[i], propertySymbol.Type, scope, labelFail, null);
            }

            return;
        }

        // Unary/binary logical patterns can be emitted in branch form directly.
        if (pattern is BoundUnaryPattern unaryPattern)
        {
            if (unaryPattern.Kind == BoundUnaryPatternKind.Not)
            {
                var scrutineeClr = ResolveClrType(inputType);
                var scrutineeLocal = scrutineeLocal2 ?? ILGenerator.DeclareLocal(scrutineeClr);
                ILGenerator.Emit(OpCodes.Stloc, scrutineeLocal);

                var labelInnerFailed = ILGenerator.DefineLabel();
                ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
                EmitPatternBranchFalse(unaryPattern.Pattern, inputType, scope, labelInnerFailed, scrutineeLocal);

                // Inner pattern matched => `not` fails.
                ILGenerator.Emit(OpCodes.Br, labelFail);
                ILGenerator.MarkLabel(labelInnerFailed);
                return;
            }

            throw new InvalidOperationException($"Unexpected bound unary pattern kind '{unaryPattern.Kind}'.");
        }

        if (pattern is BoundBinaryPattern binaryPattern)
        {
            var scrutineeClr = ResolveClrType(inputType);
            var scrutineeLocal = scrutineeLocal2 ?? ILGenerator.DeclareLocal(scrutineeClr);
            ILGenerator.Emit(OpCodes.Stloc, scrutineeLocal);

            if (binaryPattern.Kind == BoundPatternKind.And)
            {
                ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
                EmitPatternBranchFalse(binaryPattern.Left, inputType, scope, labelFail, scrutineeLocal);

                var rightInput = EmitAndReceiver(binaryPattern, inputType, scrutineeLocal);
                EmitPatternBranchFalse(binaryPattern.Right, rightInput, scope, labelFail, null);
                return;
            }

            if (binaryPattern.Kind == BoundPatternKind.Or)
            {
                var labelTryRight = ILGenerator.DefineLabel();
                var labelSuccess = ILGenerator.DefineLabel();

                ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
                EmitPatternBranchFalse(binaryPattern.Left, inputType, scope, labelTryRight, scrutineeLocal);
                ILGenerator.Emit(OpCodes.Br, labelSuccess);

                ILGenerator.MarkLabel(labelTryRight);
                ILGenerator.Emit(OpCodes.Ldloc, scrutineeLocal);
                EmitPatternBranchFalse(binaryPattern.Right, inputType, scope, labelFail, scrutineeLocal);

                ILGenerator.MarkLabel(labelSuccess);
                return;
            }

            throw new InvalidOperationException($"Unexpected bound binary pattern kind '{binaryPattern.Kind}'.");
        }

        // Unary/binary/tuple/property/deconstruct: fall back to bool form for now.
        // (You can migrate these later for fully structured decompile.)
        EmitPattern(pattern, inputType, scope, scrutineeLocal2);
        ILGenerator.Emit(OpCodes.Brfalse, labelFail);
    }
}
