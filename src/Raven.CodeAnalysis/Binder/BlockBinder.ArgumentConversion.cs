using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ArgumentConversionServices
{
    protected BoundExpression[] ConvertArguments(
        ImmutableArray<ParameterSymbol> parameters,
        IReadOnlyList<BoundArgument> arguments,
        SyntaxNode? callSyntax = null,
        ParameterSymbol? receiverParameter = null,
        SyntaxNode? receiverSyntax = null) =>
        ArgumentConversion.Convert(this, _diagnostics, parameters, arguments, callSyntax, receiverParameter, receiverSyntax);

    private bool ReportStructUnionArgumentMayBeDefault(
        ParameterSymbol parameter,
        TypeSymbol parameterType,
        BoundExpression expression,
        SyntaxNode? syntaxNode)
    {
        if (syntaxNode is null || parameterType.TryGetUnion() is not { TypeKind: TypeKind.Struct })
            return false;

        if (expression.Type?.TryGetUnion() is not { TypeKind: TypeKind.Struct })
            return false;

        if (!StructUnionDefaultStateFlow.ExpressionMayBeDefault(expression, syntaxNode, TryGetCachedBoundNode))
            return false;

        var parameterName = string.IsNullOrEmpty(parameter.Name)
            ? "<unnamed>"
            : parameter.Name;
        var unionType = parameterType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        _diagnostics.ReportStructUnionArgumentMayBeDefault(parameterName, unionType, syntaxNode.GetLocation());
        return true;
    }

    private BoundExpression[] ConvertInvocationArguments(
        MethodSymbol method,
        BoundArgument[] invocationArguments,
        BoundExpression? extensionReceiver,
        SyntaxNode receiverSyntax,
        SyntaxNode callSyntax,
        out BoundExpression? convertedExtensionReceiver)
    {
        convertedExtensionReceiver = null;

        if (method.IsExtensionMethod && OverloadArgumentMapper.IsExtensionReceiver(extensionReceiver))
        {
            var parameters = method.Parameters;
            convertedExtensionReceiver = ConvertSingleArgument(
                extensionReceiver!,
                parameters[0],
                receiverSyntax);

            if (parameters.Length == 1)
                return Array.Empty<BoundExpression>();

            return ConvertArguments(parameters.RemoveAt(0), invocationArguments, callSyntax, parameters[0], receiverSyntax);
        }

        return ConvertArguments(method.Parameters, invocationArguments, callSyntax);
    }

    private BoundExpression ConvertSingleArgument(BoundExpression argument, ParameterSymbol parameter, SyntaxNode syntax) =>
        ArgumentConversion.Single(this, _diagnostics, argument, parameter, syntax, ordinary: false);

    protected static bool SupportsArgumentCount(ImmutableArray<ParameterSymbol> parameters, int providedCount) =>
        OverloadArgumentMapper.SupportsArgumentCount(parameters, providedCount);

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
        CreateTempLocal("outDiscard", type, syntax ?? RequiredSemanticModel.SyntaxTree.GetRoot());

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
