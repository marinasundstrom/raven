using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : TruthOperatorServices
{
    TypeSymbol UserDefinedOperatorServices.ErrorType => Compilation.ErrorTypeSymbol;

    TypeSymbol UserDefinedOperatorServices.UnitType => Compilation.UnitTypeSymbol;

    OverloadResolutionResult UserDefinedOperatorServices.Resolve(ImmutableArray<MethodSymbol> methods,
        BoundArgument[] arguments, SyntaxNode? syntax) =>
        OverloadResolver.ResolveOverload(methods, arguments, Compilation, binder: this,
            canBindLambda: EnsureLambdaCompatible, callSyntax: syntax);

    BoundExpression UserDefinedOperatorServices.Ambiguous(SyntaxKind kind, ImmutableArray<MethodSymbol> candidates, Location? location)
    {
        _diagnostics.ReportCallIsAmbiguous($"operator {OperatorFacts.GetDisplayText(kind)}", candidates, location ?? Location.None);
        return ErrorExpression(reason: BoundExpressionReason.Ambiguous, candidates: AsSymbolCandidates(candidates));
    }

    BoundExpression[] UserDefinedOperatorServices.Convert(MethodSymbol method, BoundArgument[] arguments,
        SyntaxNode? syntax, Location? location)
    {
        ReportMemberUseDiagnostics(method, syntax?.GetLocation() ?? location ?? Location.None);
        return ConvertArguments(method.Parameters, arguments, syntax);
    }

    LocalSymbol UserDefinedOperatorServices.Temporary(string name, TypeSymbol type, SyntaxNode? syntax) =>
        CreateTempLocal(name, type, syntax ?? RequiredSemanticModel.SyntaxTree.GetRoot());

    BoundExpression UserDefinedOperatorServices.HasValue(BoundExpression value) => CreateNullableHasValueCondition(value);

    BoundLiteralExpression UserDefinedOperatorServices.Boolean(bool value) => CreateBoolLiteral(value);

    TypeSymbol TruthOperatorServices.BooleanType => Compilation.GetSpecialType(SpecialType.System_Boolean);

    Conversion TruthOperatorServices.Classify(TypeSymbol source, TypeSymbol target) =>
        Compilation.ClassifyConversion(source, target);

    BoundExpression TruthOperatorServices.Apply(BoundExpression value, TypeSymbol target, Conversion conversion, SyntaxNode syntax) =>
        ApplyConversion(value, target, conversion, syntax);

    BoundExpression TruthOperatorServices.InvalidCondition(TypeSymbol source, TypeSymbol target, Location location)
    {
        ReportCannotConvertFromTypeToType(source, target, location);
        return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
    }

    BoundExpression TruthOperatorServices.InvalidLogical(SyntaxKind kind, BoundExpression left, BoundExpression right, Location? location)
    {
        _diagnostics.ReportOperatorCannotBeAppliedToOperandsOfTypes(OperatorFacts.GetDisplayText(kind),
            left.Type.ToDisplayString(), right.Type.ToDisplayString(), location ?? Location.None);
        return ErrorExpression(reason: BoundExpressionReason.UnsupportedOperation);
    }

    private static ImmutableArray<Symbol> AsSymbolCandidates(ImmutableArray<MethodSymbol> methods)
    {
        if (methods.IsDefaultOrEmpty)
            return ImmutableArray<Symbol>.Empty;

        return ImmutableArray<Symbol>.CastUp(methods);
    }

    private BoundLiteralExpression CreateBoolLiteral(bool value)
    {
        var boolType = Compilation.GetSpecialType(SpecialType.System_Boolean);
        var kind = value ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral;
        return new BoundLiteralExpression(kind, value, boolType);
    }

    protected override BoundExpression BindBooleanCondition(BoundExpression condition, SyntaxNode syntax)
        => HasExpressionErrors(condition) ? condition : TruthOperatorBinding.Condition(this, condition, syntax);
}
