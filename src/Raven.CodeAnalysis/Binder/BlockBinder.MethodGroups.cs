using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : MethodGroupServices
{
    private MethodGroupBinding? _invocationResolver;

    private BoundExpression BindInvocationOnMethodGroup(BoundMethodGroupExpression methodGroup, InvocationExpressionSyntax syntax)
        => (_invocationResolver ??= new MethodGroupBinding(this)).Bind(_diagnostics, methodGroup, syntax);

    TypeSymbol? MethodGroupServices.Target(InvocationExpressionSyntax syntax) => GetScopedTargetType(syntax);

    TypeSymbol MethodGroupServices.TypeArgument(TypeSyntax syntax) =>
        BindTypeSyntaxAsExpression(syntax).Type ?? Compilation.ErrorTypeSymbol;

    BoundExpression MethodGroupServices.Construct(NamedTypeSymbol type, InvocationExpressionSyntax syntax) =>
        BindConstructorInvocation(type, syntax, receiverSyntax: syntax.Expression, receiver: null);

    BoundInvocationExpression MethodGroupServices.Invoke(MethodSymbol method, BoundArgument[] arguments,
        BoundExpression? receiver, BoundExpression? extension, SyntaxNode receiverSyntax, InvocationExpressionSyntax syntax)
    {
        var converted = ConvertInvocationArguments(method, arguments, extension, receiverSyntax, syntax, out var source);
        ReportMemberUseDiagnostics(method, syntax.Expression.GetLocation());
        return new BoundInvocationExpression(method, converted, receiver, source);
    }

    private ImmutableArray<MethodSymbol> FilterInvocationCandidatesForArgumentBinding(
        ImmutableArray<MethodSymbol> methods, SeparatedSyntaxList<ArgumentSyntax> arguments, BoundExpression? receiver = null)
        => MethodGroupBinding.Filter(Compilation, methods, arguments.Count, receiver);

    protected BoundArgument[] BindInvocationArgumentsWithCandidateTargetTypes(
        ImmutableArray<MethodSymbol> methods,
        SeparatedSyntaxList<ArgumentSyntax> arguments,
        out bool hasErrors,
        BoundExpression? receiver = null,
        TypeSymbol? pipeReceiverType = null,
        ImmutableArray<TypeSymbol> explicitTypeArguments = default)
        => InvocationArgumentBinding.Bind(this, methods, arguments, out hasErrors, receiver, pipeReceiverType, explicitTypeArguments);

    Binder InvocationArgumentServices.Scope => this;

    TypeSymbol InvocationArgumentServices.NormalizeTarget(TypeSymbol type) => UnwrapAlias(UnwrapTaskLikeTargetType(type));

    bool InvocationArgumentServices.IsNaturalValue(ExpressionSyntax expression)
    {
        BoundExpression value;
        using (_diagnostics.CreateNonReportingScope())
            value = BindExpression(expression);
        RemoveCachedBoundNode(expression);
        return value is not BoundMethodGroupExpression && !HasExpressionErrors(value);
    }

    BoundExpression InvocationArgumentServices.BindArgument(ArgumentSyntax argument, TypeSymbol? target, RefKind kind) =>
        InvocationOperandBinding.Bind(this, _diagnostics, argument, target, kind);

    void InvocationArgumentServices.Forget(ExpressionSyntax expression) => RemoveCachedBoundNode(expression);

    void InvocationArgumentServices.RecordTargets(FunctionExpressionSyntax lambda, ImmutableArray<MethodSymbol> methods,
        int index, bool extension, TypeSymbol? receiver, bool pipe, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions) =>
        RecordLambdaTargets(lambda, methods, index, extension, receiver, pipe, substitutions);

    bool InvocationResolutionServices.Compatible(ParameterSymbol parameter, BoundFunctionExpression lambda) =>
        EnsureLambdaCompatible(parameter, lambda);

    void InvocationResolutionServices.ReportUse(MethodSymbol method, Location location) => ReportMemberUseDiagnostics(method, location);

    bool InvocationResolutionServices.ConstraintFailure(OverloadResolutionResult result, Location location) =>
        ReportTypeArgumentConstraintFailureIfPresent(result, location);
}
