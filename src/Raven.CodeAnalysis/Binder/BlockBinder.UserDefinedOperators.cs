using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : UserDefinedOperatorServices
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
        CreateTempLocal(name, type, syntax ?? SemanticModel.SyntaxTree.GetRoot());

    BoundExpression UserDefinedOperatorServices.HasValue(BoundExpression value) => CreateNullableHasValueCondition(value);

    BoundLiteralExpression UserDefinedOperatorServices.Boolean(bool value) => CreateBoolLiteral(value);
}
