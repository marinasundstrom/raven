using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering : LinearBranchEmitter, LinearPatternEmitter
{
    private bool LowerPattern(BoundExpression input, BoundPattern pattern, int fail, SyntaxNode syntax, bool atStatementBoundary = false)
    {
        // Pattern evaluation starts with its subject: preserve the caller's empty-stack
        // boundary for early returns and async suspension in that subject.
        if (!LowerValue(input, atStatementBoundary: atStatementBoundary)) return false;
        return patterns.Lower(ref this, input.Type, pattern, fail, syntax);
    }

    private bool LowerGrapheme(string text, SyntaxNode syntax)
    {
        if (!model.Compilation.Options.UseGraphemeChar ||
            !LinearGrapheme.TryEmitLiteral(bodyTypes, instructions, model.Compilation.GetSpecialType(SpecialType.System_Char), text, syntax))
            return Reject("grapheme construction contract unavailable", syntax);
        return true;
    }

    private bool LowerBranch(BoundExpression condition, int target, bool jumpIfTrue, SyntaxNode syntax, bool atStatementBoundary) =>
        new LinearBranches(bodyTypes, instructions).Lower(ref this, condition, target, jumpIfTrue, syntax, atStatementBoundary);

    bool LinearBranchEmitter.BranchValue(BoundExpression expression, bool atStatementBoundary) =>
        LowerValue(expression, atStatementBoundary: atStatementBoundary);

    bool LinearBranchEmitter.BranchPattern(BoundIsPatternExpression test, int fail, SyntaxNode syntax, bool atStatementBoundary) =>
        LowerPattern(test.Expression, test.Pattern, fail, syntax, atStatementBoundary);

    bool LinearPatternEmitter.UseGraphemeChar => model.Compilation.Options.UseGraphemeChar;

    NamedTypeSymbol LinearPatternEmitter.PatternType(SpecialType specialType) => model.Compilation.GetSpecialType(specialType);

    bool LinearPatternEmitter.EmitCandidate(BoundExpression expression) => LowerValue(expression);

    bool LinearPatternEmitter.BindPattern(BoundDesignator designator, TypeSymbol input, SyntaxNode syntax) =>
        PatternDesignator(designator, input, syntax);

    bool LinearPatternEmitter.RejectPattern(string detail, SyntaxNode syntax) => Reject(detail, syntax);

    private bool PatternDesignator(BoundDesignator designator, TypeSymbol input, SyntaxNode syntax)
    {
        if (!patterns.Bindings.TryBind(designator, input, syntax, out var slot))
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
