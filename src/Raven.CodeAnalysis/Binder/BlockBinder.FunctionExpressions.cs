using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : LambdaReturnServices, LambdaBindingServices, LambdaBodyServices, LambdaCandidateServices
{
    private BoundExpression BindLambdaExpression(FunctionExpressionSyntax syntax)
    {
        var parameterSyntaxes = BoundUnboundFunctionExpression.GetParameterSyntaxes(syntax);
        var hasAnyExplicitParameterType = parameterSyntaxes.Any(p => p.TypeAnnotation?.Type is not null);

        SyntaxToken? asyncKeywordToken = syntax switch
        {
            SimpleFunctionExpressionSyntax simple => simple.AsyncKeyword,
            ParenthesizedFunctionExpressionSyntax parenthesized => parenthesized.AsyncKeyword,
            _ => null
        };
        SyntaxToken? staticKeywordToken = syntax switch
        {
            SimpleFunctionExpressionSyntax simple => simple.StaticKeyword,
            ParenthesizedFunctionExpressionSyntax parenthesized => parenthesized.StaticKeyword,
            _ => null
        };

        var isAsyncLambda = asyncKeywordToken.HasValue &&
            asyncKeywordToken.Value.Kind == SyntaxKind.AsyncKeyword &&
            !asyncKeywordToken.Value.IsMissing;
        var isStaticLambda = staticKeywordToken.HasValue &&
            staticKeywordToken.Value.Kind == SyntaxKind.StaticKeyword &&
            !staticKeywordToken.Value.IsMissing;

        var targetType = GetTargetType(syntax);
        if (targetType is NullableTypeSymbol nullableTargetType)
            targetType = nullableTargetType.UnderlyingType;

        if (targetType is NamedTypeSymbol nominal && Compilation.GetNominalCallableTarget(nominal) is { } callable)
        {
            targetType = callable;
        }

        // Minimal APIs have overloads that accept `RequestDelegate` and `Delegate`.
        // If the lambda has explicit parameter type annotations, do not let the argument-binding
        // phase force the lambda into `RequestDelegate` (which would rewrite parameters to HttpContext
        // and hide real diagnostics like unknown identifiers inside the body).
        // Leave it unshaped here; overload resolution will still be able to pick the correct overload.
        if (hasAnyExplicitParameterType &&
            targetType is NamedTypeSymbol tNamed &&
            tNamed.TypeKind == TypeKind.Delegate &&
            tNamed.Name == "RequestDelegate" &&
            string.Equals(tNamed.ContainingNamespace?.ToDisplayString(), "Microsoft.AspNetCore.Http", StringComparison.Ordinal))
        {
            targetType = null;
        }

        var candidateDelegates = GetLambdaDelegateTargets(syntax);
        if (candidateDelegates.IsDefaultOrEmpty)
            candidateDelegates = ComputeLambdaDelegateTargets(syntax);

        // If the target context is `System.Delegate` / `System.MulticastDelegate` (common when an API
        // accepts an untyped handler), do NOT force the lambda to match any cached candidate delegate
        // (like RequestDelegate). We only want those candidates for optional parameter-type inference,
        // not for shaping the lambda's return type.
        if (targetType is NamedTypeSymbol namedTarget &&
            namedTarget.ContainingNamespace?.ToDisplayString() == "System" &&
            (namedTarget.Name == "Delegate" || namedTarget.Name == "MulticastDelegate"))
        {
            candidateDelegates = ImmutableArray<NamedTypeSymbol>.Empty;
        }

        NamedTypeSymbol? targetDelegate = targetType as NamedTypeSymbol;
        if (targetDelegate?.TypeKind != TypeKind.Delegate)
            targetDelegate = null;

        // Stage 1 expression trees: for Expression<TDelegate> targets, infer lambda shape
        // from the inner delegate the same way we do for direct delegate targets.
        if (targetDelegate is null &&
            TryGetLambdaTargetDelegateFromContext(syntax, targetType, out var contextDelegate))
        {
            targetDelegate = contextDelegate;
        }

        if (targetDelegate is not null && candidateDelegates.IsDefault)
        {
            candidateDelegates = ImmutableArray.Create(targetDelegate);
        }
        else if (targetDelegate is not null && !candidateDelegates.Contains(targetDelegate, SymbolEqualityComparer.Default))
        {
            candidateDelegates = candidateDelegates.Add(targetDelegate);
        }

        if (candidateDelegates.IsDefault)
            candidateDelegates = ImmutableArray<NamedTypeSymbol>.Empty;

        NamedTypeSymbol? primaryDelegate = targetDelegate;
        var targetSignature = primaryDelegate?.GetDelegateInvokeMethod();

        var initialReturnType = targetSignature?.ReturnType ?? Compilation.ErrorTypeSymbol;
        var lambdaSymbol = new SourceLambdaSymbol(
            parameters: [],
            initialReturnType,
            _containingSymbol,
            _containingSymbol as NamedTypeSymbol ?? _containingSymbol.ContainingType as NamedTypeSymbol,
            _containingSymbol.ContainingNamespace,
            [syntax.GetLocation()],
            GetDeclaringSyntaxReferences(syntax),
            isAsync: isAsyncLambda);
        var lambdaBinder = new FunctionExpressionBinder(lambdaSymbol, this, syntax);

        var suppressedDiagnostics = LambdaParameterBinding.Bind(this, _diagnostics, lambdaBinder, lambdaSymbol,
            syntax, parameterSyntaxes, targetSignature, candidateDelegates);
        var parameterSymbols = lambdaSymbol.Parameters;

        var returnTypeSyntax = LambdaBodyReplay.ReturnAnnotation(syntax);

        var context = LambdaReturnInference.Prepare(Compilation, _diagnostics, lambdaBinder, lambdaSymbol,
            returnTypeSyntax, targetSignature?.ReturnType, candidateDelegates, out var annotatedReturnType, out var hasInvalidAsyncReturnType);

        var lambdaBodySyntax = LambdaBodyReplay.BodyExpression(syntax);
        var lambdaBodySyntaxNode = LambdaBinding.BodySyntax(syntax);
        var bodyExpr = LambdaBodyBinding.BindInitial(this, _diagnostics, lambdaBinder, lambdaSymbol, parameterSyntaxes,
            lambdaBodySyntax, context, returnTypeSyntax is null,
            out var inferredIteratorReturn, out var hasIteratorBody);

        var returnType = LambdaReturnInference.Select(Compilation, Compilation, lambdaSymbol, bodyExpr,
            annotatedReturnType, inferredIteratorReturn, hasIteratorBody, primaryDelegate, candidateDelegates,
            out var selected, out var inferred);
        primaryDelegate = selected;
        targetSignature = primaryDelegate?.GetDelegateInvokeMethod();

        TypeSymbol? expectedBodyType = returnType;
        if (isAsyncLambda && !hasIteratorBody)
        {
            expectedBodyType = AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, returnType) ?? expectedBodyType;
        }

        if (!lambdaSymbol.IsIterator &&
            expectedBodyType is not null &&
            expectedBodyType is not TypeParameterSymbol &&
            inferred is not null &&
            inferred.TypeKind != TypeKind.Error &&
            expectedBodyType.TypeKind != TypeKind.Error &&
            !hasInvalidAsyncReturnType)
        {
            if (ShouldDiscardLambdaBodyResult(expectedBodyType, inferred))
            {
                bodyExpr = DiscardLambdaBodyResult(bodyExpr);
            }
            else if (!IsAssignable(expectedBodyType, inferred, out var conversion))
            {
                ReportCannotConvertFromTypeToType(
                    inferred.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    expectedBodyType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    GetLambdaBodyConversionDiagnosticLocation(syntax, lambdaBodySyntaxNode));
            }
            else
            {
                bodyExpr = ApplyConversion(bodyExpr, expectedBodyType, conversion, lambdaBodySyntax);
            }
        }

        lambdaBinder.CacheLambdaBodyBinders(lambdaBodySyntaxNode);

        var capturedVariables = LambdaBodyBinding.Captures(lambdaBinder, bodyExpr, lambdaSymbol);
        RefSafetyDiagnosticReporter.ReportCaptures(
            capturedVariables,
            syntax.GetLocation(),
            _diagnostics);
        if (lambdaSymbol is SourceLambdaSymbol { IsIterator: true } iteratorLambda)
            RefSafetyDiagnosticReporter.ReportIteratorStorage(bodyExpr, iteratorLambda, _diagnostics);
        RefSafetyDiagnosticReporter.Report(
            bodyExpr,
            lambdaBodySyntaxNode.GetLocation(),
            expressionResultEscapes: lambdaSymbol.ReturnType.SpecialType != SpecialType.System_Unit,
            _diagnostics);

        if (isStaticLambda)
        {
            foreach (var captured in capturedVariables)
            {
                var location = captured.Locations.FirstOrDefault() ?? syntax.GetLocation();
                _diagnostics.ReportStaticFunctionExpressionCannotCapture(captured.Name, location);
            }
        }

        if (lambdaSymbol is SourceLambdaSymbol sourceLambdaSymbol)
        {
            sourceLambdaSymbol.SetCapturedVariables(capturedVariables);
            sourceLambdaSymbol.SetClosureFrameType(capturedVariables.Length != 0
                ? ClosureFrameSymbolFactory.Create(sourceLambdaSymbol)
                : null);
        }

        var lambdaHasBodyErrors = HasExpressionErrors(bodyExpr);

        lambdaSymbol.SetReturnType(returnType);
        var delegateType = primaryDelegate is not null &&
            targetSignature is not null &&
            (hasInvalidAsyncReturnType || SymbolEqualityComparer.Default.Equals(returnType, targetSignature.ReturnType)) &&
            LambdaParameterBinding.Matches(parameterSymbols, targetSignature.Parameters)
            ? primaryDelegate
            : parameterSymbols.Any(static parameter => parameter.RefKind != RefKind.None)
                ? Compilation.GetMethodReferenceDelegate(lambdaSymbol)
                : Compilation.CreateFunctionTypeSymbol(parameterSymbols.Select(p => p.Type).ToArray(), returnType);

        if (!lambdaHasBodyErrors &&
            targetDelegate is not null &&
            targetSignature is not null &&
            targetSignature.Parameters.Length != parameterSymbols.Length)
        {
            ReportCannotConvertFromTypeToType(
                delegateType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                targetDelegate.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                syntax.GetLocation());
        }

        lambdaSymbol.SetDelegateType(delegateType);

        if (isAsyncLambda && lambdaSymbol is SourceLambdaSymbol asyncLambda)
        {
            var containsAwait = AsyncLowerer.ContainsAwait(bodyExpr) ||
                Compilation.ContainsAwaitExpressionOutsideNestedFunctions(lambdaBodySyntaxNode);
            asyncLambda.SetContainsAwait(containsAwait);

            if (containsAwait)
            {
                RefSafetyDiagnosticReporter.ReportLocalsAcrossAwait(bodyExpr, _diagnostics);
                RefSafetyDiagnosticReporter.ReportParametersAcrossAwait(asyncLambda, _diagnostics);
            }

            if (!containsAwait && !asyncLambda.IsIterator)
            {
                var location = asyncKeywordToken?.GetLocation() ?? syntax.GetLocation();
                _diagnostics.ReportAsyncLacksAwait("lambda expression", location);
            }

            AsyncIteratorCancellationUtilities.ReportDiagnostics(Compilation, asyncLambda, asyncLambda.IteratorKind, _diagnostics);
        }

        var boundLambda = new BoundFunctionExpression(parameterSymbols, returnType, bodyExpr, lambdaSymbol, delegateType, capturedVariables, candidateDelegates);

        boundLambda.AttachUnbound(new BoundUnboundFunctionExpression(lambdaSymbol, syntax, parameterSyntaxes,
            candidateDelegates, suppressedDiagnostics));

        // This bind can be provisional while overload resolution is still exploring delegate candidates.
        // Avoid leaking stale body-node bindings (e.g. x: Error) into the semantic cache; selected replay
        // will rebind and repopulate body nodes with the final delegate shape.
        var isProvisionalCandidateBind =
            syntax.Parent is ArgumentSyntax &&
            !candidateDelegates.IsDefaultOrEmpty &&
            candidateDelegates.Length > 1;

        if (!isProvisionalCandidateBind)
            CacheBoundNode(syntax, boundLambda);

        if (isProvisionalCandidateBind)
            ClearCachedLambdaBodyNodes(lambdaBodySyntaxNode);

        return boundLambda;
    }

    private bool TryGetLambdaTargetDelegateFromContext(
        FunctionExpressionSyntax syntax,
        TypeSymbol? contextualTargetType,
        out NamedTypeSymbol delegateType)
    {
        delegateType = null!;

        if (contextualTargetType is NamedTypeSymbol directDelegate &&
            directDelegate.TypeKind == TypeKind.Delegate)
        {
            delegateType = directDelegate;
            return true;
        }

        if (contextualTargetType is not null &&
            TryGetExpressionTreeDelegateType(contextualTargetType, out var expressionDelegate))
        {
            delegateType = expressionDelegate;
            return true;
        }

        // Fallback for local declaration initializers where contextual target typing can be missing.
        if (syntax.Parent is EqualsValueClauseSyntax
            {
                Parent: VariableDeclaratorSyntax
                {
                    TypeAnnotation: { Type: { } annotatedTypeSyntax }
                }
            })
        {
            var annotatedType = ResolveTypeSyntaxOrError(annotatedTypeSyntax);

            if (annotatedType is NamedTypeSymbol annotatedDelegate &&
                annotatedDelegate.TypeKind == TypeKind.Delegate)
            {
                delegateType = annotatedDelegate;
                return true;
            }

            if (TryGetExpressionTreeDelegateType(annotatedType, out expressionDelegate))
            {
                delegateType = expressionDelegate;
                return true;
            }
        }

        return false;
    }

    private void ReportSelectedLambdaReturnDiagnostics(BoundFunctionExpression lambda, TypeSymbol targetType) =>
        LambdaReturnAnalysis.ReportDiagnostics(Compilation, this, _diagnostics, lambda, targetType);

    bool LambdaReturnServices.RequiresDiagnostic(BoundExpression expression, TypeSymbol targetType) =>
        ShouldAttemptConversion(expression) && !IsAssignable(targetType, expression, out _);

    void LambdaReturnServices.ReportConversion(BoundExpression expression, TypeSymbol targetType, Location location) =>
        ReportCannotConvertExpressionToType(expression, targetType, location);

    private ImmutableArray<NamedTypeSymbol> GetLambdaDelegateTargets(FunctionExpressionSyntax syntax)
    {
        if (_lambdaDelegateTargets.TryGetValue(syntax, out var targets))
            return targets;

        return ImmutableArray<NamedTypeSymbol>.Empty;
    }

    private ImmutableArray<NamedTypeSymbol> ComputeLambdaDelegateTargets(FunctionExpressionSyntax syntax)
    {
        if (syntax.Parent is not ArgumentSyntax argument ||
            argument.Parent is not ArgumentListSyntax argumentList)
        {
            return ImmutableArray<NamedTypeSymbol>.Empty;
        }

        var invocation = argumentList.Parent as InvocationExpressionSyntax;
        if (invocation is null)
            return ImmutableArray<NamedTypeSymbol>.Empty;

        var argumentExpression = argument.Expression;
        var parameterIndex = 0;
        foreach (var candidate in argumentList.Arguments)
        {
            if (candidate == argument)
                break;
            parameterIndex++;
        }

        ImmutableArray<MethodSymbol> methods = default;
        var extensionReceiverImplicit = false;
        TypeSymbol? extensionReceiverType = null;
        var callSiteArgumentCount = argumentList.Arguments.Count;

        switch (invocation.Expression)
        {
            case MemberAccessExpressionSyntax or MemberBindingExpressionSyntax:
                {
                    // Suppress diagnostics: this is a speculative re-bind to discover
                    // candidate delegate types. Any lookup failures here are spurious.
                    using (_diagnostics.CreateNonReportingScope())
                    {
                        var boundMember = invocation.Expression is MemberAccessExpressionSyntax access
                            ? BindMemberAccessExpression(access)
                            : BindMemberBindingExpression((MemberBindingExpressionSyntax)invocation.Expression);
                        if (boundMember is BoundMethodGroupExpression methodGroup)
                        {
                            extensionReceiverImplicit = methodGroup.Receiver is not null &&
                                methodGroup.Methods.All(static method => method.IsExtensionMethod);
                            if (extensionReceiverImplicit)
                                extensionReceiverType = methodGroup.Receiver?.Type;
                            methods = LambdaCandidates.Filter(this, methodGroup.Methods, parameterIndex, argumentExpression, extensionReceiverImplicit, callSiteArgumentCount);
                        }
                        else if (boundMember is BoundMemberAccessExpression { Receiver: var receiver, Member: MethodSymbol method })
                        {
                            extensionReceiverImplicit = receiver is not null && IsExtensionReceiver(receiver);
                            if (extensionReceiverImplicit)
                                extensionReceiverType = receiver?.Type;
                            methods = ImmutableArray.Create(method);
                        }
                    }

                    break;
                }

            case IdentifierNameSyntax identifier:
                {
                    var candidates = new SymbolQuery(identifier.Identifier.ValueText)
                        .LookupMethods(this)
                        .ToImmutableArray();

                    var accessible = GetAccessibleMethods(candidates, identifier.Identifier.GetLocation(), reportIfInaccessible: false);
                    if (!accessible.IsDefaultOrEmpty)
                    {
                        methods = LambdaCandidates.Filter(this, accessible, parameterIndex, argumentExpression, implicitExtension: false, callSiteArgumentCount);
                    }

                    break;
                }
        }

        if (methods.IsDefaultOrEmpty)
            return ImmutableArray<NamedTypeSymbol>.Empty;

        var delegates = LambdaCandidates.Collect(this, methods, parameterIndex, extensionReceiverImplicit,
            extensionReceiverType, false, null, []);
        SetLambdaTargets(syntax, delegates);
        return delegates;
    }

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
        var targets = LambdaCandidates.Collect(this, methods, parameterIndex, extensionReceiverImplicit,
            receiverType, pipeReceiverImplicit, preInferredSubstitutions, GetLambdaDelegateTargets(lambda));
        SetLambdaTargets(lambda, targets);
    }

    private void SetLambdaTargets(FunctionExpressionSyntax lambda, ImmutableArray<NamedTypeSymbol> targets)
    {
        if (targets.IsDefaultOrEmpty)
            _lambdaDelegateTargets.Remove(lambda);
        else
            _lambdaDelegateTargets[lambda] = targets;
    }

    NamedTypeSymbol? LambdaCandidateServices.NominalTarget(NamedTypeSymbol type) => Compilation.GetNominalCallableTarget(type);

    bool LambdaCandidateServices.Unify(TypeSymbol pattern, TypeSymbol receiver, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions) =>
        TryUnifyExtensionReceiverType(pattern, receiver, substitutions);

    TypeSymbol LambdaCandidateServices.Substitute(TypeSymbol type, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions) =>
        SubstituteTypeParameters(type, substitutions);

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

    ImmutableArray<Symbol> LambdaBodyServices.Captures(FunctionExpressionBinder binder, BoundExpression body, SourceLambdaSymbol symbol, Location location)
    {
        var captures = LambdaBodyBinding.Captures(binder, body, symbol);
        RefSafetyDiagnosticReporter.ReportCaptures(captures, location, _diagnostics);
        return captures;
    }

    void LambdaBodyServices.Publish(FunctionExpressionSyntax syntax, BoundFunctionExpression result)
    {
        _lambdaDelegateTargets[syntax] = result.CandidateDelegates;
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

    private static Location GetLambdaBodyConversionDiagnosticLocation(
        FunctionExpressionSyntax syntax,
        SyntaxNode fallback)
    {
        var body = LambdaBodyReplay.BodyExpression(syntax);
        if (body is not BlockSyntax block)
            return body.GetLocation();

        return block.Statements.LastOrDefault() switch
        {
            ReturnStatementSyntax { Expression: { } expression } => expression.GetLocation(),
            ExpressionStatementSyntax expressionStatement => expressionStatement.Expression.GetLocation(),
            _ => fallback.GetLocation(),
        };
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
