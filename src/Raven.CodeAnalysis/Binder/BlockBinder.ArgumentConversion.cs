using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ArgumentConversionServices
{
    BoundExpression ArgumentConversionServices.Optional(ParameterSymbol parameter, SyntaxNode? callSyntax) =>
        CreateOptionalArgument(parameter, callSyntax);

    BoundExpression ArgumentConversionServices.Interpolate(InterpolatedStringExpressionSyntax syntax, BoundExpression value,
        ImmutableArray<ParameterSymbol> parameters, BoundExpression[] converted, int index, out bool handler)
    {
        var parameter = parameters[index];
        var type = parameter.Type;
        handler = Compilation.IsInterpolationHandler(type);
        if (handler)
            return InterpolationHandlerBinding.Bind(this, (NamedTypeSymbol)parameter.GetByRefElementType(), syntax, parameters, converted, index);

        if (Compilation.IsFormattableInterpolationTarget(type) && !Compilation.IsFormattableInterpolationTarget(value.Type))
            value = InterpolationCaptureBinding.Formattable(this, syntax);

        return Compilation.IsInterpolationCapture(type) && !SymbolEqualityComparer.IgnoringNullability.Equals(type, value.Type)
            ? BindExpressionWithTargetType(syntax, type)
            : value;
    }

    BoundExpression ArgumentConversionServices.DeclareOut(ArgumentSyntax syntax, TypeSymbol type) =>
        InvocationOperandBinding.DeclareOut(this, _diagnostics, syntax, type, RefKind.Out);

    LocalSymbol ArgumentConversionServices.Discard(TypeSymbol type, SyntaxNode? syntax) =>
        CreateTempLocal("outDiscard", type, syntax ?? SemanticModel.SyntaxTree.GetRoot());

    BoundExpression ArgumentConversionServices.BindLambda(BoundFunctionExpression lambda, TypeSymbol type)
    {
        var bound = BindLambdaToDelegateIfNeeded(lambda, type);
        if (ReferenceEquals(bound, lambda))
            ReportSelectedLambdaReturnDiagnostics(lambda, type);
        return bound;
    }

    BoundFunctionExpression? ArgumentConversionServices.Replay(BoundFunctionExpression lambda, NamedTypeSymbol type) =>
        Lambdas.Replay(lambda, type);

    bool ArgumentConversionServices.HasLambdaErrors(BoundFunctionExpression lambda) => HasExpressionErrors(lambda);

    bool ArgumentConversionServices.Classify(TypeSymbol type, BoundExpression value, out TypeSymbol target, out Conversion conversion) =>
        TryClassifyParameterArgument(type, value, out target, out conversion);

    void ArgumentConversionServices.RememberDelegate(SyntaxNode syntax, BoundDelegateCreationExpression value) =>
        CacheBoundNode(syntax, value);
}
