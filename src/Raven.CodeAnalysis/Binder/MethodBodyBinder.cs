using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal class MethodBodyBinder(MethodSymbol methodSymbol, Binder parent) : BlockBinder(methodSymbol, parent), OutParameterFlow
{
    private readonly MethodSymbol _methodSymbol = methodSymbol;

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

    public override SemanticModel? SemanticModel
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

            return null;
        }
    }

    public override BoundBlockStatement BindBlockStatement(BlockStatementSyntax block)
    {
        if (!IsMethodLikeBodyBlock(block))
            return base.BindBlockStatement(block);

        if (TryGetCachedBoundNode(block) is BoundBlockStatement cached)
            return cached;

        var prologue = BindNamedParameterPatterns(_methodSymbol);
        var body = BindMethodBlock(block, prologue);
        if (InferAsyncReturnType(block, body))
            body = BindMethodBlock(block, prologue);

        return FinalizeMethodBody(block, body);
    }

    private BoundBlockStatement BindMethodBlock(BlockStatementSyntax block, ImmutableArray<BoundStatement> prologue)
    {
        var body = base.BindBlockStatement(block);
        return prologue.IsEmpty ? body : new BoundBlockStatement(prologue.Concat(body.Statements), body.LocalsToDispose, body.IntroduceILScope);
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
        if (InferAsyncReturnType(clause, bound))
            bound = BindArrowExpressionClauseCore(clause);

        return FinalizeMethodBody(clause, bound);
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
            var targetType = GetTrailingExpressionTargetType(GetAsyncResultType());
            var convertedExpression = expression;

            if (expression is BoundMethodGroupExpression group && targetType is NamedTypeSymbol { TypeKind: TypeKind.Delegate } target)
            {
                convertedExpression = BindLocalMethodGroup(group, target, clause.Expression);
            }
            else if (convertedExpression.Type is { } sourceType &&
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
                else if (RejectUnprovenRange(expression, targetType, conversion, clause.Expression))
                {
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

    private bool InferAsyncReturnType(SyntaxNode syntax, BoundBlockStatement bound)
    {
        if (_methodSymbol is not SourceMethodSymbol
            {
                RequiresAsyncReturnTypeInference: true,
                AsyncReturnTypeInferenceComplete: false
            } sourceMethod)
            return false;

        sourceMethod.SetReturnType(AsyncReturnTypeUtilities.InferAsyncReturnType(Compilation, bound));
        sourceMethod.CompleteAsyncReturnTypeInference();
        RemoveCachedBoundNode(syntax);
        return true;
    }

    private BoundBlockStatement FinalizeMethodBody(SyntaxNode bodySyntax, BoundBlockStatement bound)
    {
        // Resolve once after inference, when the final signature is available.
        var asyncResult = GetAsyncResultType();
        var target = GetTrailingExpressionTargetType(asyncResult);
        var trailing = bound.Statements.LastOrDefault() as BoundExpressionStatement;
        if (bodySyntax is BlockStatementSyntax blockSyntax && !_methodSymbol.IsIterator && trailing is null)
            ReportMissingReturnIfNeeded(blockSyntax, bound, asyncResult ?? target);
        ReportUnassignedOutParametersIfNeeded(bodySyntax, bound);

        var unit = Compilation.UnitTypeSymbol;
        if (trailing is not null && !_methodSymbol.IsIterator &&
            _methodSymbol is not SourceMethodSymbol { ShouldDeferAsyncReturnDiagnostics: true } &&
            (asyncResult is null || !SymbolEqualityComparer.Default.Equals(asyncResult, unit)) &&
            !SymbolEqualityComparer.Default.Equals(target, unit))
        {
            if (!(trailing.Expression is BoundInvocationExpression invocation && BoundNodeFacts.IsTerminalRuntimeFault(invocation.Method)) &&
                trailing.Expression.Type is TypeSymbol t &&
                !_methodSymbol.ReturnType.ContainsErrorType() &&
                !t.ContainsErrorType() &&
                !IsAssignable(target, trailing.Expression, out _))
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
                    target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    exprLocation);
            }
            if (bodySyntax is BlockStatementSyntax body &&
                body.Statements.LastOrDefault() is ExpressionStatementSyntax last &&
                Compilation.GetInt32RangeRefinement(target) is not null &&
                IsAssignable(target, trailing.Expression, out var conversion))
                RejectUnprovenRange(trailing.Expression, target, conversion, last.Expression);
        }

        if (_methodSymbol is SourceMethodSymbol { IsAsync: true } asyncMethod)
            AnalyzeAsyncBody(bodySyntax, asyncMethod, bound);

        if (_methodSymbol is SourceMethodSymbol { IsIterator: true } iteratorMethod)
            RefSafetyDiagnosticReporter.ReportIteratorStorage(bound, iteratorMethod, _diagnostics);

        RefSafetyDiagnosticReporter.Report(
            bound,
            bodySyntax.GetLocation(),
            expressionResultEscapes: target.SpecialType != SpecialType.System_Unit,
            _diagnostics);

        CacheBoundNode(bodySyntax, bound);
        return bound;
    }

    private void ReportMissingReturnIfNeeded(BlockStatementSyntax blockSyntax, BoundBlockStatement bound, TypeSymbol requiredReturnType)
    {
        if (requiredReturnType.ContainsErrorType() ||
            requiredReturnType.SpecialType is SpecialType.System_Unit or SpecialType.System_Void)
            return;

        // Lowering supports implicit returns from trailing if/else branches.
        // Avoid reporting a missing return when that rewrite would succeed.
        var unitType = Compilation.UnitTypeSymbol;
        if (!ReferenceEquals(ImplicitReturnRewriter.RewriteIfNeeded(requiredReturnType, unitType, bound), bound))
            return;

        var controlFlow = RequiredSemanticModel.AnalyzeControlFlowInternal(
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
        AsyncDiagnosticUtilities.AnalyzeBody(Compilation, _diagnostics, bodySyntax, asyncMethod, bound);
        AsyncIteratorCancellationUtilities.ReportDiagnostics(Compilation, asyncMethod, asyncMethod.IteratorKind, _diagnostics);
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
            OutParameterAssignmentAnalyzer.Analyze(this, outputs.DrainToImmutable(), bound, _diagnostics,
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

    private TypeSymbol? GetAsyncResultType() => _methodSymbol.IsAsync
        ? AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, _methodSymbol.ReturnType)
        : null;

    private TypeSymbol GetTrailingExpressionTargetType(TypeSymbol? asyncResult)
    {
        var returnType = _methodSymbol.ReturnType;
        if (asyncResult is null || returnType is ErrorTypeSymbolImplementation ||
            _methodSymbol is SourceMethodSymbol { HasAsyncReturnTypeError: true } or SourceLambdaSymbol { HasAsyncReturnTypeError: true } ||
            AsyncReturnTypeUtilities.IsNonGenericTaskLike(returnType))
            return returnType;

        return asyncResult;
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
