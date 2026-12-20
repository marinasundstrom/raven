using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering : LinearBranchEmitter, LinearPatternEmitter, LinearPatternAssignmentEmitter
{
    private bool LowerPattern(BoundExpression input, BoundPattern pattern, int fail, SyntaxNode syntax, bool atStatementBoundary = false)
    {
        // Pattern evaluation starts with its subject: preserve the caller's empty-stack
        // boundary for early returns and async suspension in that subject.
        if (!LowerValue(input, atStatementBoundary: atStatementBoundary)) return false;
        if (input.Type is not { } inputType) return Reject("pattern subject requires a type", syntax);
        return patterns.Lower(ref this, inputType, pattern, fail, syntax);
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

    NamedTypeSymbol? LinearPatternEmitter.PatternCollection(NamedTypeSymbol type, bool keyed) => model.Compilation.PatternCollection(type, keyed);

    bool LinearPatternEmitter.UseGraphemeChar => model.Compilation.Options.UseGraphemeChar;

    NamedTypeSymbol LinearPatternEmitter.PatternType(SpecialType specialType) => model.Compilation.GetSpecialType(specialType);

    bool LinearPatternEmitter.EmitCandidate(BoundExpression expression) => LowerValue(expression);

    bool LinearPatternEmitter.BindPattern(BoundDesignator designator, TypeSymbol input, SyntaxNode syntax) =>
        patternAssignments.Bind(ref this, designator, input, syntax);

    bool LinearPatternEmitter.RejectPattern(string detail, SyntaxNode syntax) => Reject(detail, syntax);

    bool LinearPatternAssignmentEmitter.PatternValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary, bool materializeUnit) =>
        LowerValue(expression, expected, atStatementBoundary, materializeUnit);

    Conversion LinearPatternAssignmentEmitter.PatternConversion(TypeSymbol input, TypeSymbol target) =>
        model.Compilation.ClassifyConversion(input, target, includeUserDefined: false);

    bool LinearPatternAssignmentEmitter.HoistedReceiver(NamedTypeSymbol owner, SyntaxNode syntax) =>
        Receiver(null, owner, syntax);

    bool LinearPatternAssignmentEmitter.RejectBinding(string detail, SyntaxNode syntax) => Reject(detail, syntax);
}
