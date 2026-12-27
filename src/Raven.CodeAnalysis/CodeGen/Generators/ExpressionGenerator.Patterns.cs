using System;

namespace Raven.CodeAnalysis.CodeGen;

internal partial class ExpressionGenerator
{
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

    internal void EmitPattern(BoundPattern pattern, TypeSymbol inputType, Generator? scope = null, IILocal? scrutineeLocal2 = null)
        => PatternEmission.Match(this, pattern, inputType, scope ?? this, scrutineeLocal2);

    internal void EmitPatternTestBranchFalse(BoundPattern pattern, TypeSymbol inputType, Generator scope,
        ILLabel labelFail, IILocal? scrutineeLocal2 = null)
        => PatternEmission.BranchFalse(this, pattern, inputType, scope, labelFail, scrutineeLocal2);
}
