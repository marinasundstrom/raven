using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : LambdaReturnServices, LambdaBindingServices, InitialLambdaServices, LambdaTargetServices
{
    private BoundExpression BindLambdaExpression(FunctionExpressionSyntax syntax)
    {
        var result = InitialLambdaBinding.Bind(this, syntax, GetTargetType(syntax));
        // A provisional body must not populate the semantic cache before overload replay.
        if (syntax.Parent is ArgumentSyntax && result.CandidateDelegates.Length > 1)
            ClearCachedLambdaBodyNodes(LambdaBinding.BodySyntax(syntax));
        else
            CacheBoundNode(syntax, result);
        return result;
    }

    FunctionExpressionServices InitialLambdaServices.Conversions => Compilation;
    AttributeValidationServices InitialLambdaServices.Attributes => Compilation;

    private LambdaTargets? _lambdaTargets;
    private LambdaTargets DelegateTargets => _lambdaTargets ??= new(this);

    ImmutableArray<NamedTypeSymbol> InitialLambdaServices.Candidates(FunctionExpressionSyntax syntax) =>
        DelegateTargets.Candidates(syntax);

    BoundExpression LambdaTargetServices.ProbeMember(ExpressionSyntax expression)
    {
        // Speculative member lookup must not publish diagnostics before overload replay.
        using var scope = _diagnostics.CreateNonReportingScope();
        return expression is MemberAccessExpressionSyntax access
            ? BindMemberAccessExpression(access)
            : BindMemberBindingExpression((MemberBindingExpressionSyntax)expression);
    }

    ImmutableArray<MethodSymbol> LambdaTargetServices.LookupAccessible(IdentifierNameSyntax identifier)
    {
        var candidates = new SymbolQuery(identifier.Identifier.ValueText).LookupMethods(this).ToImmutableArray();
        return GetAccessibleMethods(candidates, identifier.Identifier.GetLocation(), reportIfInaccessible: false);
    }

    bool InitialLambdaServices.HasBodyErrors(BoundExpression body) => HasExpressionErrors(body);

    TypeSymbol InitialLambdaServices.NaturalDelegate(SourceLambdaSymbol symbol)
    {
        var parameters = symbol.Parameters;
        foreach (var parameter in parameters)
            if (parameter.RefKind != RefKind.None)
                return Compilation.GetMethodReferenceDelegate(symbol);

        var types = parameters.IsEmpty ? Array.Empty<TypeSymbol>() : new TypeSymbol[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
            types[i] = parameters[i].Type;
        return Compilation.CreateFunctionTypeSymbol(types, symbol.ReturnType);
    }

    private void ReportSelectedLambdaReturnDiagnostics(BoundFunctionExpression lambda, TypeSymbol targetType) =>
        LambdaReturnAnalysis.ReportDiagnostics(Compilation, this, _diagnostics, lambda, targetType);

    bool LambdaReturnServices.RequiresDiagnostic(BoundExpression expression, TypeSymbol targetType) =>
        ShouldAttemptConversion(expression) && !IsAssignable(targetType, expression, out _);

    void LambdaReturnServices.ReportConversion(BoundExpression expression, TypeSymbol targetType, Location location) =>
        ReportCannotConvertExpressionToType(expression, targetType, location);

    private void RecordLambdaTargets(
        ExpressionSyntax argumentExpression,
        ImmutableArray<MethodSymbol> methods,
        int parameterIndex,
        bool extensionReceiverImplicit = false,
        TypeSymbol? receiverType = null,
        bool pipeReceiverImplicit = false,
        Dictionary<TypeParameterSymbol, TypeSymbol>? preInferredSubstitutions = null)
    {
        if (argumentExpression is not FunctionExpressionSyntax lambda)
            return;
        DelegateTargets.Record(lambda, methods, parameterIndex, extensionReceiverImplicit, receiverType, pipeReceiverImplicit, preInferredSubstitutions);
    }

    NamedTypeSymbol? LambdaCandidateServices.NominalTarget(NamedTypeSymbol type) => Compilation.GetNominalCallableTarget(type);

    private LambdaBinding? _lambdas;
    private LambdaBinding Lambdas => _lambdas ??= new(this);

    private bool EnsureLambdaCompatible(ParameterSymbol parameter, BoundFunctionExpression lambda) =>
        Lambdas.Accepts(parameter, lambda);

    FunctionExpressionServices LambdaBindingServices.Functions => Compilation;
    LambdaReplayInstrumentation LambdaBindingServices.Counters => Compilation.PerformanceInstrumentation.LambdaReplay;
    bool LambdaBindingServices.HasErrors(BoundFunctionExpression lambda) => HasFunctionExpressionErrors(lambda);
    bool LambdaBindingServices.HasBinding(SyntaxNode syntax) => TryGetCachedBoundNode(syntax) is not null;

    BoundFunctionExpression? LambdaBindingServices.BindBody(BoundUnboundFunctionExpression unbound, NamedTypeSymbol delegateType)
    {
        var counters = Compilation.PerformanceInstrumentation.LambdaReplay;
        counters.RecordBindingInvocation();
        var result = LambdaBodyReplay.Bind(this, unbound, delegateType);
        if (result is null)
            counters.RecordBindingFailure();
        else
            counters.RecordBindingSuccess();
        return result;
    }

    Symbol LambdaBodyServices.Owner => _containingSymbol;
    AsyncReturnTypeServices LambdaBodyServices.Returns => Compilation;
    SyntaxReference[] LambdaBodyServices.References(SyntaxNode syntax) => GetDeclaringSyntaxReferences(syntax);
    TypeSymbol LambdaBodyServices.Resolve(TypeSyntax syntax) => ResolveTypeSyntaxOrError(syntax);

    Binder LambdaBodyServices.Parent => this;
    TypeSymbol LambdaBodyServices.UnwrapTarget(TypeSymbol target) => UnwrapTaskLikeTargetType(UnwrapAlias(target));

    BoundExpression? LambdaBodyServices.ConvertResult(BoundExpression body, TypeSymbol source, TypeSymbol target, ExpressionSyntax syntax)
    {
        if (ShouldDiscardLambdaBodyResult(target, source))
            return DiscardLambdaBodyResult(body);
        return IsAssignable(target, source, out var conversion) ? ApplyConversion(body, target, conversion, syntax) : null;
    }

    void LambdaBodyServices.Publish(FunctionExpressionSyntax syntax, BoundFunctionExpression result)
    {
        DelegateTargets.Set(syntax, result.CandidateDelegates);
        CacheBoundNode(syntax, result);
    }

    private bool ShouldDiscardLambdaBodyResult(TypeSymbol expectedBodyType, TypeSymbol actualBodyType)
    {
        var unitType = Compilation.GetSpecialType(SpecialType.System_Unit);

        if (!SymbolEqualityComparer.Default.Equals(expectedBodyType, unitType) &&
            expectedBodyType.SpecialType != SpecialType.System_Void)
        {
            return false;
        }

        return !SymbolEqualityComparer.Default.Equals(actualBodyType, unitType) &&
               actualBodyType.SpecialType != SpecialType.System_Void;
    }

    private BoundBlockExpression DiscardLambdaBodyResult(BoundExpression body)
    {
        return new BoundBlockExpression(
            [new BoundExpressionStatement(body)],
            Compilation.GetSpecialType(SpecialType.System_Unit));
    }

    private void ClearCachedLambdaBodyNodes(SyntaxNode bodyNode)
    {
        RemoveCachedBoundNode(bodyNode);
        foreach (var child in bodyNode.DescendantNodes())
        {
            RemoveCachedBoundNode(child);
        }
    }

    private void ReportSuppressedLambdaDiagnostics(IEnumerable<BoundArgument> arguments)
    {
        foreach (var argument in arguments)
        {
            if (argument.Expression is BoundFunctionExpression { Unbound: { } unbound })
                unbound.ReportSuppressedDiagnostics(_diagnostics);
        }
    }

    private static bool HasArgumentBindingErrors(IEnumerable<BoundArgument> arguments)
    {
        foreach (var argument in arguments)
        {
            if (HasExpressionErrors(argument.Expression))
                return true;
        }

        return false;
    }

    private bool HasExistingArgumentErrors(SeparatedSyntaxList<ArgumentSyntax> arguments)
    {
        foreach (var argument in arguments)
        {
            var expression = argument.Expression;
            if (expression is null)
                continue;

            var span = expression.Span;
            foreach (var diagnostic in _diagnostics.AsEnumerable())
            {
                if (diagnostic.Severity != DiagnosticSeverity.Error ||
                    diagnostic.Location is null)
                {
                    continue;
                }

                if (diagnostic.Location.SourceSpan.IntersectsWith(span))
                    return true;
            }
        }

        return false;
    }
}
