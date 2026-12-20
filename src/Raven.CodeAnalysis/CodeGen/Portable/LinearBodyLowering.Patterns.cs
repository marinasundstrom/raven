using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using OperatorKind = Raven.CodeAnalysis.BinaryOperatorKind;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering
{
    private bool LowerPattern(BoundExpression input, BoundPattern pattern, int fail, SyntaxNode syntax, bool atStatementBoundary = false)
    {
        // Pattern evaluation starts with its subject: preserve the caller's empty-stack
        // boundary for early returns and async suspension in that subject.
        if (!LowerValue(input, atStatementBoundary: atStatementBoundary)) return false;
        return PatternValue(input.Type, pattern, fail, syntax);
    }

    private bool LowerGrapheme(string text, SyntaxNode syntax)
    {
        if (!model.Compilation.Options.UseGraphemeChar ||
            !LinearGrapheme.TryEmitLiteral(bodyTypes, instructions, model.Compilation.GetSpecialType(SpecialType.System_Char), text, syntax))
            return Reject("grapheme construction contract unavailable", syntax);
        return true;
    }

    private bool LowerBranch(BoundExpression condition, int target, bool jumpIfTrue, SyntaxNode syntax, bool atStatementBoundary = false)
    {
        if (condition is BoundParenthesizedExpression parenthesized)
            return LowerBranch(parenthesized.Expression, target, jumpIfTrue, syntax, atStatementBoundary);
        if (condition is BoundUnaryExpression { Operator.OperatorKind: BoundUnaryOperatorKind.LogicalNot } negated)
            return LowerBranch(negated.Operand, target, !jumpIfTrue, syntax, atStatementBoundary);
        if (condition is BoundBinaryExpression { Operator.MethodSymbol: null } logical &&
            logical.Operator.OperatorKind is OperatorKind.LogicalAnd or OperatorKind.LogicalOr)
        {
            bool shortCircuitOnTrue = logical.Operator.OperatorKind == OperatorKind.LogicalOr;
            if (shortCircuitOnTrue == jumpIfTrue)
                return LowerBranch(logical.Left, target, jumpIfTrue, syntax, atStatementBoundary) && LowerBranch(logical.Right, target, jumpIfTrue, syntax, atStatementBoundary);
            var skipped = instructions.DefineLabel();
            if (!LowerBranch(logical.Left, skipped, shortCircuitOnTrue, syntax, atStatementBoundary) ||
                !LowerBranch(logical.Right, target, jumpIfTrue, syntax, atStatementBoundary)) return false;
            Add(LinearInstructionKind.Label, syntax, skipped);
            return true;
        }
        // Resource guards need only a reference null test, even on profiles
        // without general case patterns. Invert the branch for "is not null".
        if (condition is BoundIsPatternExpression nullTest &&
            nullTest.Pattern is BoundNotPattern
            {
                Pattern: BoundConstantPattern
                {
                    Designator: null,
                    Expression: BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral }
                }
            } &&
            nullTest.Expression.Type.IsReferenceType && capabilities?.Allows(LinearInstructionKind.ReferenceIsNull) == true &&
            TryType(nullTest.Expression.Type, false, out var referenceType) && capabilities.Allows(referenceType))
        {
            if (!LowerValue(nullTest.Expression, atStatementBoundary: atStatementBoundary)) return false;
            Add(LinearInstructionKind.ReferenceIsNull, syntax);
            Add(jumpIfTrue ? LinearInstructionKind.BranchFalse : LinearInstructionKind.BranchTrue, syntax, target);
            return true;
        }
        if (condition is BoundIsPatternExpression pattern && capabilities?.AllowsCasePatterns == true)
        {
            if (!jumpIfTrue) return LowerPattern(pattern.Expression, pattern.Pattern, target, syntax, atStatementBoundary);
            var failed = instructions.DefineLabel();
            if (!LowerPattern(pattern.Expression, pattern.Pattern, failed, syntax, atStatementBoundary)) return false;
            Add(LinearInstructionKind.Branch, syntax, target);
            Add(LinearInstructionKind.Label, syntax, failed);
            return true;
        }
        if (!LowerValue(condition, atStatementBoundary: atStatementBoundary)) return false;
        Add(jumpIfTrue ? LinearInstructionKind.BranchTrue : LinearInstructionKind.BranchFalse, syntax, target);
        return true;
    }

    private bool PatternPayload(TypeSymbol input, BoundPattern pattern, int fail, SyntaxNode syntax)
    {
        // A successfully extracted payload already has its declared type.
        // Like the CLR emitter, bind an exact declaration without an isinst
        // test, which would incorrectly reject a valid nullable payload.
        if (pattern is BoundDeclarationPattern declaration &&
            CallableSignature.SameStorageType(input, declaration.DeclaredType))
            return PatternDesignator(declaration.Designator, input, syntax);
        return PatternValue(input, pattern, fail, syntax);
    }

    private bool PatternValue(TypeSymbol input, BoundPattern pattern, int fail, SyntaxNode syntax)
    {
        if (pattern is BoundDiscardPattern) { Add(LinearInstructionKind.Pop, syntax); return true; }
        if (pattern is BoundAndPattern conjunction &&
            input.SpecialType is SpecialType.System_Int32 or SpecialType.System_Int64 &&
            !conjunction.GetDesignators().Any() && TryType(input, false, out var conjunctionType) &&
            capabilities?.Allows(conjunctionType) == true)
        {
            // Each predicate consumes its input. Spill once so the right
            // predicate sees the same value, only after the left succeeds.
            var subject = locals.Reserve(conjunctionType);
            Add(LinearInstructionKind.StoreLocal, syntax, subject);
            Add(LinearInstructionKind.LoadLocal, syntax, subject);
            if (!PatternValue(input, conjunction.Left, fail, syntax)) return false;
            Add(LinearInstructionKind.LoadLocal, syntax, subject);
            return PatternValue(input, conjunction.Right, fail, syntax);
        }
        if (pattern is BoundComparisonPattern comparison &&
            LinearPatternComparisons.TryInteger(input, comparison, out var integerTest))
        {
            if (!LowerValue(comparison.Value)) return false;
            integerTest.Emit(instructions, syntax);
            Add(LinearInstructionKind.BranchFalse, syntax, fail);
            return true;
        }
        if (pattern is BoundComparisonPattern { Operator: BoundComparisonPatternOperator.Equals or BoundComparisonPatternOperator.NotEquals } equality &&
            TryType(input, false, out var equalityInput) && capabilities?.Allows(equalityInput) == true)
        {
            var objectType = model.Compilation.GetSpecialType(SpecialType.System_Object);
            if (equality.Value.Type is not { } valueType ||
                comparisons.BeginObject(objectType, memberAccess, input, syntax, out var storage, out var left) is not { } objectEquals)
                return Reject("runtime value pattern requires Object equality", syntax);
            if (!LowerValue(equality.Value)) return false;
            comparisons.FinishObject(objectEquals, storage, left, valueType,
                equality.Operator == BoundComparisonPatternOperator.NotEquals, syntax, fail);
            return true;
        }
        if (pattern is BoundNotPattern negated && !negated.GetDesignators().Any())
        {
            var accepted = instructions.DefineLabel();
            if (!PatternValue(input, negated.Pattern, accepted, syntax)) return false;
            Add(LinearInstructionKind.Branch, syntax, fail);
            Add(LinearInstructionKind.Label, syntax, accepted);
            return true;
        }
        if (pattern is BoundDeclarationPattern { Designator: BoundSingleVariableDesignator } capture &&
            patternReceiver.TryCapture(input, capture.DeclaredType, syntax, fail))
            return PatternDesignator(capture.Designator, capture.DeclaredType, syntax);
        if (pattern is BoundConstantPattern constant && patternReceiver.UsesReferenceStorage(input) &&
            LinearConstantPattern.IsNull(constant) &&
            constant.Designator is null or BoundDiscardDesignator && capabilities?.Allows(LinearInstructionKind.ReferenceIsNull) == true)
        {
            Add(LinearInstructionKind.ReferenceIsNull, syntax);
            Add(LinearInstructionKind.BranchFalse, syntax, fail);
            return true;
        }
        if (pattern is BoundConstantPattern character && input.SpecialType == SpecialType.System_Char &&
            character.Designator is null or BoundDiscardDesignator &&
            model.Compilation.Options.UseGraphemeChar &&
            LinearGrapheme.Text(character.LiteralType?.ConstantValue ?? (character.Expression as BoundLiteralExpression)?.Value) is { } graphemeText)
        {
            if (input is not NamedTypeSymbol owner ||
                !LinearGrapheme.TryComparison(bodyTypes, memberAccess, owner, out var graphemeTest))
                return Reject("grapheme equality contract unavailable", syntax);
            graphemeTest.EmitReceiver(instructions, locals, syntax);
            if (!LowerGrapheme(graphemeText, syntax)) return false;
            Add(LinearInstructionKind.ValueInstanceCall, syntax, method: graphemeTest.Method);
            Add(LinearInstructionKind.BranchFalse, syntax, fail);
            return true;
        }
        if (pattern is BoundDeclarationPattern { Designator: BoundDiscardDesignator } tested &&
            patternReceiver.CanTest(input, tested.DeclaredType))
        {
            instructions.Add(new(LinearInstructionKind.TypeTest, syntax, Type: tested.DeclaredType));
            Add(LinearInstructionKind.BranchFalse, syntax, fail);
            return true;
        }
        if (pattern is BoundDeconstructPattern { Designator: null or BoundDiscardDesignator } deconstruct)
        {
            if (patternReceiver.Deconstruction(input, deconstruct.ReceiverType, deconstruct.NarrowedType, syntax, fail) is { } receiverError)
                return Reject(receiverError, syntax);
            if (patternBindings.Deconstruct(deconstruct, memberAccess, syntax, out var firstOutput) is { } error)
                return Reject(error, syntax);
            for (var index = 0; index < deconstruct.Arguments.Length; index++)
            {
                Add(LinearInstructionKind.LoadLocal, syntax, firstOutput + index);
                if (!PatternPayload(deconstruct.DeconstructMethod.Parameters[index].Type, deconstruct.Arguments[index], fail, syntax)) return false;
            }
            return true;
        }
        if (pattern is BoundDeclarationPattern declaration && CallableSignature.SameStorageType(input, declaration.DeclaredType))
            return PatternDesignator(declaration.Designator, input, syntax);
        if (pattern is BoundPropertyPattern propertyPattern &&
            patternReceiver.TryProperty(input, propertyPattern.ReceiverType, syntax, fail, out var receiverSlot))
        {
            foreach (var propertyMember in propertyPattern.Properties)
            {
                if (propertyPattern.ReceiverType is ArrayTypeSymbol &&
                    propertyMember.Member is PropertySymbol { ContainingType.SpecialType: SpecialType.System_Array, Name: "Length" })
                {
                    if (capabilities?.Allows(LinearInstructionKind.ArrayLength) != true)
                        return Reject("target does not support array length patterns", syntax);
                    Add(LinearInstructionKind.LoadLocal, syntax, receiverSlot);
                    Add(LinearInstructionKind.ArrayLength, syntax);
                    if (!PatternPayload(propertyMember.Type, propertyMember.Pattern, fail, syntax)) return false;
                    continue;
                }
                if (propertyMember.Member is not PropertySymbol { GetMethod: { IsStatic: false } accessor } || !memberAccess.SupportsInstanceCall(accessor))
                    return Reject("unsupported property pattern member", syntax);
                instructions.Add(new(propertyPattern.ReceiverType.IsValueType ? LinearInstructionKind.LocalAddress : LinearInstructionKind.LoadLocal, syntax, receiverSlot, Type: propertyPattern.ReceiverType));
                Add(LinearBodyMembers.InstanceCallKind(accessor), syntax, method: accessor);
                if (!PatternPayload(propertyMember.Type, propertyMember.Pattern, fail, syntax)) return false;
            }
            if (propertyPattern.Designator is { } designator)
            {
                Add(LinearInstructionKind.LoadLocal, syntax, receiverSlot);
                return PatternDesignator(designator, propertyPattern.ReceiverType, syntax);
            }
            return true;
        }
        if (pattern is BoundConstantPattern { Expression: { } candidate, Designator: null or BoundDiscardDesignator })
        {
            if (LinearConstantPattern.IsText(input, candidate))
            {
                var textOwner = model.Compilation.GetSpecialType(SpecialType.System_String);
                if (comparisons.BeginText(textOwner, syntax, fail) is not { } equals)
                    return Reject("string constant pattern requires text equality", syntax);
                if (!LowerValue(candidate)) return false;
                Add(LinearInstructionKind.Call, syntax, method: equals);
                Add(LinearInstructionKind.BranchFalse, syntax, fail);
                return true;
            }
            if (LinearConstantPattern.TryScalar(input, candidate, out var scalar))
            {
                scalar.NormalizeEnum(instructions, syntax);
                if (!LowerValue(candidate)) return false;
                scalar.Finish(instructions, syntax, fail);
                return true;
            }
        }
        if (!LinearUnionPattern.TryExtract(input, pattern, bodyTypes, memberAccess, locals, instructions, syntax, fail, out var payload))
            return Reject("unsupported pattern " + pattern.GetType().Name + " from " + input.ToDisplayString() + " to " + pattern.Type.ToDisplayString(), syntax);
        if (pattern is BoundUnionMemberPattern member)
        {
            Add(LinearInstructionKind.LoadLocal, syntax, payload.Slot);
            return PatternPayload(payload.PayloadType, member.Pattern, fail, syntax);
        }
        if (pattern is BoundDeclarationPattern extracted)
        {
            Add(LinearInstructionKind.LoadLocal, syntax, payload.Slot);
            return PatternDesignator(extracted.Designator, payload.PayloadType, syntax);
        }
        var casePattern = (BoundCasePattern)pattern;
        var parameters = casePattern.CaseSymbol.ConstructorParameters;
        if (casePattern.Arguments.Length != parameters.Length)
            return Reject("case payload arity mismatch", syntax);
        for (var i = 0; i < parameters.Length; i++)
        {
            if (payload.LoadProperty(casePattern.CaseSymbol, parameters[i].Name, memberAccess, instructions, syntax) is not { } propertyType)
                return Reject("unsupported case payload accessor", syntax);
            if (!PatternPayload(propertyType, casePattern.Arguments[i], fail, syntax)) return false;
        }
        if (casePattern.Designator is not null)
        {
            Add(LinearInstructionKind.LoadLocal, syntax, payload.Slot);
            return PatternDesignator(casePattern.Designator, payload.PayloadType, syntax);
        }
        return true;
    }

    private bool PatternDesignator(BoundDesignator designator, TypeSymbol input, SyntaxNode syntax)
    {
        if (!patternBindings.TryBind(designator, input, syntax, out var slot))
            return Reject("unsupported pattern binding", syntax);
        if (designator is BoundSingleVariableDesignator variable &&
            source.ContainingType is SynthesizedAsyncStateMachineTypeSymbol machine &&
            machine.TryGetHoistedLocalField(variable.Local, out var field))
        {
            if (!memberAccess.SupportsField(field) || !Receiver(null, machine, syntax))
                return Reject("unsupported hoisted pattern binding", syntax);
            Add(LinearInstructionKind.LoadLocal, syntax, slot);
            instructions.Add(new(LinearInstructionKind.StoreField, syntax, Field: field));
        }
        return true;
    }
}
