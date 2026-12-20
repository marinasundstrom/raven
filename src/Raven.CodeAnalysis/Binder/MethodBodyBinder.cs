using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

class MethodBodyBinder : BlockBinder, OutParameterFlow
{
    private readonly MethodSymbol _methodSymbol;

    public MethodBodyBinder(MethodSymbol methodSymbol, Binder parent)
        : base(methodSymbol, parent)
    {
        _methodSymbol = methodSymbol;
    }

    public override Compilation Compilation
    {
        get
        {
            if (ParentBinder?.Compilation is { } compilation)
                return compilation;

            if (_methodSymbol.ContainingAssembly is SourceAssemblySymbol assemblySymbol)
                return assemblySymbol.Compilation;

            return base.Compilation;
        }
    }

    public override SemanticModel SemanticModel
    {
        get
        {
            if (ParentBinder?.SemanticModel is { } semanticModel)
                return semanticModel;

            if (_methodSymbol.ContainingAssembly is SourceAssemblySymbol assemblySymbol &&
                _methodSymbol.DeclaringSyntaxReferences.FirstOrDefault()?.SyntaxTree is { } syntaxTree)
            {
                return assemblySymbol.Compilation.GetSemanticModel(syntaxTree);
            }

            return base.SemanticModel;
        }
    }

    public override BoundBlockStatement BindBlockStatement(BlockStatementSyntax block)
    {
        if (!IsMethodLikeBodyBlock(block))
            return base.BindBlockStatement(block);

        if (TryGetCachedBoundNode(block) is BoundBlockStatement cached)
            return cached;

        var prologue = BindNamedParameterPatterns(_methodSymbol);
        BoundBlockStatement BindBody()
        {
            var body = base.BindBlockStatement(block);
            return prologue.IsEmpty ? body : new BoundBlockStatement(prologue.Concat(body.Statements), body.LocalsToDispose, body.IntroduceILScope);
        }

        return FinalizeMethodBody(block, BindBody(), BindBody);
    }

    private static bool IsMethodLikeBodyBlock(BlockStatementSyntax block)
    {
        return block.Parent switch
        {
            BaseMethodDeclarationSyntax => true,
            FunctionStatementSyntax => true,
            AccessorDeclarationSyntax => true,
            _ => false,
        };
    }

    protected override BoundNode BindArrowExpressionClause(ArrowExpressionClauseSyntax clause)
    {
        if (TryGetCachedBoundNode(clause) is BoundBlockStatement cached)
            return cached;

        var bound = BindArrowExpressionClauseCore(clause);
        return FinalizeMethodBody(clause, bound, () => BindArrowExpressionClauseCore(clause));
    }

    private BoundBlockStatement BindArrowExpressionClauseCore(ArrowExpressionClauseSyntax clause)
    {
        var prologue = BindNamedParameterPatterns(_methodSymbol);
        var expression = BindExpression(clause.Expression);

        if (expression is BoundBlockExpression blockExpression && clause.Expression is BlockSyntax)
            return new BoundBlockStatement(prologue.Concat(blockExpression.Statements), blockExpression.LocalsToDispose);

        BoundStatement statement;
        if (_methodSymbol.ReturnType.SpecialType == SpecialType.System_Unit)
        {
            statement = new BoundExpressionStatement(expression);
        }
        else
        {
            var targetType = GetTrailingExpressionTargetType(_methodSymbol);
            var convertedExpression = expression;

            if (convertedExpression.Type is { } sourceType &&
                !targetType.ContainsErrorType() &&
                !sourceType.ContainsErrorType())
            {
                if (!IsAssignable(targetType, convertedExpression, out var conversion))
                {
                    ReportCannotConvertFromTypeToType(
                        sourceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        targetType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        clause.Expression.GetLocation());
                    convertedExpression = new BoundErrorExpression(targetType, null, BoundExpressionReason.TypeMismatch);
                }
                else if (!SymbolEqualityComparer.Default.Equals(sourceType, targetType))
                {
                    convertedExpression = new BoundConversionExpression(convertedExpression, targetType, conversion);
                }
            }

            if (ReportStructUnionReturnMayBeDefault(targetType, convertedExpression, clause.Expression))
            {
                convertedExpression = new BoundErrorExpression(targetType, null, BoundExpressionReason.OtherError);
            }

            statement = new BoundReturnStatement(ValidateByRefReturnExpression(_methodSymbol, convertedExpression, clause.Expression));
        }

        return new BoundBlockStatement(prologue.Add(statement));
    }

    private BoundBlockStatement FinalizeMethodBody(SyntaxNode bodySyntax, BoundBlockStatement bound, Func<BoundBlockStatement> rebind)
    {
        if (_methodSymbol is SourceMethodSymbol
            {
                RequiresAsyncReturnTypeInference: true,
                AsyncReturnTypeInferenceComplete: false
            } sourceMethod)
        {
            var inferredReturnType = AsyncReturnTypeUtilities.InferAsyncReturnType(Compilation, bound);
            sourceMethod.SetReturnType(inferredReturnType);
            sourceMethod.CompleteAsyncReturnTypeInference();

            RemoveCachedBoundNode(bodySyntax);
            bound = rebind();
        }

        ReportMissingReturnIfNeeded(bodySyntax, bound);
        ReportUnassignedOutParametersIfNeeded(bodySyntax, bound);

        var unit = Compilation.UnitTypeSymbol;
        var skipTrailingExpressionCheck = _methodSymbol.IsIterator || ShouldSkipTrailingExpressionCheck(unit);

        if (!skipTrailingExpressionCheck &&
            !SymbolEqualityComparer.Default.Equals(GetTrailingExpressionTargetType(_methodSymbol), unit))
        {
            if (bound.Statements.LastOrDefault() is BoundExpressionStatement exprStmt &&
                !(exprStmt.Expression is BoundInvocationExpression invocation && BoundNodeFacts.IsTerminalRuntimeFault(invocation.Method)) &&
                exprStmt.Expression.Type is TypeSymbol t &&
                !_methodSymbol.ReturnType.ContainsErrorType() &&
                !t.ContainsErrorType() &&
                !IsAssignable(GetTrailingExpressionTargetType(_methodSymbol), exprStmt.Expression, out _))
            {
                var exprLocation = bodySyntax switch
                {
                    BlockStatementSyntax block when block.Statements.LastOrDefault() is ExpressionStatementSyntax lastExpr
                        => lastExpr.Expression.GetLocation(),
                    ArrowExpressionClauseSyntax arrow => arrow.Expression.GetLocation(),
                    _ => bodySyntax.GetLocation()
                };
                ReportCannotConvertFromTypeToType(
                    t.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    GetTrailingExpressionTargetType(_methodSymbol).ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    exprLocation);
            }
        }

        if (_methodSymbol is SourceMethodSymbol { IsAsync: true } asyncMethod)
            AnalyzeAsyncBody(bodySyntax, asyncMethod, bound);

        if (_methodSymbol is SourceMethodSymbol { IsIterator: true } iteratorMethod)
            RefSafetyDiagnosticReporter.ReportIteratorStorage(bound, iteratorMethod, _diagnostics);

        RefSafetyDiagnosticReporter.Report(
            bound,
            bodySyntax.GetLocation(),
            expressionResultEscapes: GetTrailingExpressionTargetType(_methodSymbol).SpecialType != SpecialType.System_Unit,
            _diagnostics);

        CacheBoundNode(bodySyntax, bound);
        return bound;
    }

    private void ReportMissingReturnIfNeeded(SyntaxNode bodySyntax, BoundBlockStatement bound)
    {
        if (bodySyntax is not BlockStatementSyntax blockSyntax)
            return;

        if (_methodSymbol.IsIterator)
            return;

        var requiredReturnType = _methodSymbol.IsAsync
            ? AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, _methodSymbol.ReturnType) ?? GetTrailingExpressionTargetType(_methodSymbol)
            : GetTrailingExpressionTargetType(_methodSymbol);

        if (requiredReturnType.ContainsErrorType() ||
            requiredReturnType.SpecialType is SpecialType.System_Unit or SpecialType.System_Void)
        {
            return;
        }

        // Raven permits implicit trailing-expression returns for non-unit methods.
        // If the final bound statement is an expression statement, trailing-expression
        // validation will handle type compatibility diagnostics.
        if (bound.Statements.LastOrDefault() is BoundExpressionStatement)
            return;

        // Lowering supports implicit returns from trailing if/else branches.
        // Avoid reporting a missing return when that rewrite would succeed.
        var unitType = Compilation.UnitTypeSymbol;
        if (!ReferenceEquals(ImplicitReturnRewriter.RewriteIfNeeded(requiredReturnType, unitType, bound), bound))
            return;

        var controlFlow = SemanticModel.AnalyzeControlFlowInternal(
            new ControlFlowRegion(blockSyntax),
            blockSyntax,
            analyzeJumpPoints: false);

        if (controlFlow is { Succeeded: true, EndPointIsReachable: true })
            _diagnostics.ReportNotAllCodePathsReturnAValue(GetMissingReturnDiagnosticLocation(blockSyntax));
    }

    private static Location GetMissingReturnDiagnosticLocation(BlockStatementSyntax blockSyntax)
    {
        return blockSyntax.Parent switch
        {
            FunctionStatementSyntax function => function.Identifier.GetLocation(),
            MethodDeclarationSyntax method => method.Identifier.GetLocation(),
            OperatorDeclarationSyntax @operator => @operator.OperatorToken.GetLocation(),
            ConversionOperatorDeclarationSyntax conversion => conversion.ConversionKindKeyword.GetLocation(),
            _ => blockSyntax.GetLocation()
        };
    }

    private void AnalyzeAsyncBody(SyntaxNode bodySyntax, SourceMethodSymbol asyncMethod, BoundBlockStatement bound)
    {
        var containsAwait = AsyncLowerer.ContainsAwait(bound) ||
            Compilation.ContainsAwaitExpressionOutsideNestedFunctions(bodySyntax);
        asyncMethod.SetContainsAwait(containsAwait);

        if (containsAwait)
        {
            RefSafetyDiagnosticReporter.ReportLocalsAcrossAwait(bound, _diagnostics);
            RefSafetyDiagnosticReporter.ReportParametersAcrossAwait(asyncMethod, _diagnostics);
        }

        if (!containsAwait && !(asyncMethod.IsIterator &&
                    AsyncReturnTypeUtilities.TryGetRuntimeIterator(Compilation, asyncMethod.ReturnType, out _, out _)))
        {
            var memberDescription = AsyncDiagnosticUtilities.GetAsyncMemberDescription(asyncMethod);
            var location = AsyncDiagnosticUtilities.GetAsyncKeywordLocation(asyncMethod, bodySyntax);

            _diagnostics.ReportAsyncLacksAwait(memberDescription, location);
        }

        AsyncIteratorCancellationUtilities.ReportDiagnostics(Compilation, asyncMethod, asyncMethod.IteratorKind, _diagnostics);
    }

    private bool ShouldSkipTrailingExpressionCheck(TypeSymbol unitType)
    {
        if (_methodSymbol is SourceMethodSymbol { ShouldDeferAsyncReturnDiagnostics: true })
            return true;

        if (!_methodSymbol.IsAsync)
            return false;

        var returnType = _methodSymbol.ReturnType;

        if (returnType is ErrorTypeSymbolImplementation)
            return false;

        if (AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, returnType) is { } resultType)
        {
            if (resultType is not null && SymbolEqualityComparer.Default.Equals(resultType, unitType))
                return true;
        }

        return false;
    }

    private void ReportUnassignedOutParametersIfNeeded(SyntaxNode bodySyntax, BoundBlockStatement bound)
    {
        ImmutableArray<ParameterSymbol>.Builder? outputs = null;
        foreach (var parameter in _methodSymbol.Parameters)
        {
            if (parameter.RefKind == RefKind.Out)
                (outputs ??= ImmutableArray.CreateBuilder<ParameterSymbol>()).Add(parameter);
        }

        if (outputs is not null)
            OutParameterAssignmentAnalyzer.Analyze(this, outputs.ToImmutable(), bound, _diagnostics,
                _methodSymbol.Locations.FirstOrDefault() ?? Location.None, GetOutParameterDiagnosticLocation(bodySyntax));
    }

    private Location GetOutParameterDiagnosticLocation(SyntaxNode bodySyntax)
    {
        return bodySyntax switch
        {
            BlockStatementSyntax block => GetMissingReturnDiagnosticLocation(block),
            ArrowExpressionClauseSyntax arrow => arrow.GetLocation(),
            _ => _methodSymbol.Locations.FirstOrDefault() ?? Location.None
        };
    }

    bool OutParameterFlow.IsExhaustive(BoundMatchStatement matchStatement)
    {
        var semanticModel = SemanticModel;
        if (semanticModel?.GetSyntax(matchStatement) is not MatchStatementSyntax syntax)
            return false;

        var evaluator = new MatchExhaustivenessEvaluator(
            Compilation,
            semanticModel.TryGetCachedBoundNode);
        return evaluator.Evaluate(syntax, matchStatement, default).IsExhaustive;
    }

    bool OutParameterFlow.CanCompleteNormally(BoundStatement statement)
    {
        var semanticModel = SemanticModel;
        if (semanticModel?.GetSyntax(statement) is not StatementSyntax syntax)
            return true;

        var flow = semanticModel.AnalyzeControlFlowInternal(
            new ControlFlowRegion(syntax),
            syntax,
            analyzeJumpPoints: false);
        return flow.EndPointIsReachable;
    }

    private TypeSymbol GetTrailingExpressionTargetType(MethodSymbol method)
    {
        if (method is SourceMethodSymbol { HasAsyncReturnTypeError: true } or SourceLambdaSymbol { HasAsyncReturnTypeError: true })
            return method.ReturnType;

        var returnType = method.ReturnType;
        if (returnType is ErrorTypeSymbolImplementation)
            return returnType;

        if (method.IsAsync &&
            AsyncReturnTypeUtilities.ExtractAsyncResultType(compilation: Compilation, asyncReturnType: returnType) is { } resultType &&
            !AsyncReturnTypeUtilities.IsNonGenericTaskLike(returnType))
        {
            return resultType;
        }

        return returnType;
    }

    public override BoundNode GetOrBind(SyntaxNode node)
    {
        lock (_executionGate)
        {
            return GetOrBindCore(node);
        }
    }

    private BoundNode GetOrBindCore(SyntaxNode node)
    {
        if (TryGetCachedBoundNode(node) is BoundNode cached)
            return cached;

        if (node is BlockStatementSyntax blockStmt)
            return BindBlockStatement(blockStmt);
        if (node is BlockSyntax block)
            return BindBlock(block, allowReturn: true, isExpressionContext: false);
        if (node is ArrowExpressionClauseSyntax arrow)
            return BindArrowExpressionClause(arrow);

        return base.GetOrBind(node);
    }
}
