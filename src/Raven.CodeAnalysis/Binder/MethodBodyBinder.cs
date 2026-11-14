using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

class MethodBodyBinder : BlockBinder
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

        ReportAsyncIteratorCancellationDiagnostics(asyncMethod);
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
        var outParameters = _methodSymbol.Parameters
            .Where(static parameter => parameter.RefKind == RefKind.Out)
            .ToImmutableArray();

        if (outParameters.IsDefaultOrEmpty)
            return;

        var analyzer = new OutParameterAssignmentAnalyzer(this, outParameters);
        analyzer.Analyze(bodySyntax, bound);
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

    private void ReportAsyncIteratorCancellationDiagnostics(SourceMethodSymbol asyncMethod)
    {
        if (asyncMethod.IteratorKind != IteratorMethodKind.AsyncEnumerable)
            return;

        var attributedParameters = AsyncIteratorCancellationUtilities.GetEnumeratorCancellationParameters(Compilation, asyncMethod);
        var memberName = asyncMethod.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);

        if (attributedParameters.Length > 1)
        {
            _diagnostics.ReportMultipleEnumeratorCancellationParameters(
                memberName,
                attributedParameters[1].Locations.FirstOrDefault() ?? asyncMethod.Locations.FirstOrDefault() ?? Location.None);
            return;
        }

        if (!AsyncIteratorCancellationUtilities.ShouldWarnAboutMissingEnumeratorCancellation(
                Compilation,
                asyncMethod,
                asyncMethod.IteratorKind))
        {
            return;
        }

        var firstCancellationToken = AsyncIteratorCancellationUtilities
            .GetCancellationTokenParameters(Compilation, asyncMethod)
            .FirstOrDefault();
        if (firstCancellationToken is null)
            return;

        _diagnostics.ReportEnumeratorCancellationAttributeMissing(
            memberName,
            firstCancellationToken.Name,
            firstCancellationToken.Locations.FirstOrDefault() ?? asyncMethod.Locations.FirstOrDefault() ?? Location.None);
    }

    private sealed class OutParameterAssignmentAnalyzer
    {
        private readonly MethodBodyBinder _binder;
        private readonly ImmutableArray<ParameterSymbol> _outParameters;
        private readonly Stack<List<ImmutableHashSet<ParameterSymbol>>> _breakExitStates = new();

        public OutParameterAssignmentAnalyzer(MethodBodyBinder binder, ImmutableArray<ParameterSymbol> outParameters)
        {
            _binder = binder;
            _outParameters = outParameters;
        }

        public void Analyze(SyntaxNode bodySyntax, BoundBlockStatement body)
        {
            var state = AnalyzeBlock(body, ImmutableHashSet<ParameterSymbol>.Empty.WithComparer(SymbolEqualityComparer.Default));
            if (state.CompletesNormally)
                ReportMissing(state.Assigned, _binder.GetOutParameterDiagnosticLocation(bodySyntax));
        }

        private AnalysisState AnalyzeBlock(BoundBlockStatement block, ImmutableHashSet<ParameterSymbol> assigned)
        {
            var currentAssigned = assigned;
            var completesNormally = true;

            foreach (var statement in block.Statements)
            {
                if (!completesNormally)
                    break;

                var state = AnalyzeStatement(statement, currentAssigned);
                currentAssigned = state.Assigned;
                completesNormally = state.CompletesNormally;
            }

            return new AnalysisState(currentAssigned, completesNormally);
        }

        private AnalysisState AnalyzeStatement(BoundStatement statement, ImmutableHashSet<ParameterSymbol> assigned)
        {
            switch (statement)
            {
                case BoundBlockStatement block:
                    return AnalyzeBlock(block, assigned);
                case BoundExpressionStatement expressionStatement:
                    return AnalyzeExpression(expressionStatement.Expression, assigned);
                case BoundAssignmentStatement assignmentStatement:
                    return new AnalysisState(MarkAssignedExpression(assignmentStatement.Expression, assigned), true);
                case BoundLocalDeclarationStatement declaration:
                    var declarationState = new AnalysisState(assigned, true);
                    foreach (var declarator in declaration.Declarators)
                    {
                        if (!declarationState.CompletesNormally)
                            break;
                        if (declarator.Initializer is { } initializer)
                            declarationState = AnalyzeExpression(initializer, declarationState.Assigned);
                    }
                    return declarationState;
                case BoundReturnStatement returnStatement:
                    return AnalyzeReturn(returnStatement.Expression, assigned);
                case BoundThrowStatement:
                    return new AnalysisState(assigned, false);
                case BoundBreakStatement:
                    if (_breakExitStates.TryPeek(out var breakExitStates))
                        breakExitStates.Add(assigned);

                    return new AnalysisState(assigned, false);
                case BoundContinueStatement:
                    return new AnalysisState(assigned, false);
                case BoundIfStatement ifStatement:
                    return AnalyzeIf(ifStatement, assigned);
                case BoundWhileStatement whileStatement:
                    var condition = AnalyzeCondition(whileStatement.Condition, assigned);
                    var whileExit = condition.WhenFalse;
                    if (condition.WhenTrue.CompletesNormally)
                    {
                        var breaks = AnalyzeLoopBody(whileStatement.Body, condition.WhenTrue.Assigned);
                        whileExit = Merge(whileExit, breaks);
                    }
                    return new AnalysisState(whileExit.Assigned, whileExit.CompletesNormally && CanCompleteNormally(whileStatement));
                case BoundLoopStatement loopStatement:
                    return AnalyzeLoopBody(loopStatement.Body, assigned);
                case BoundForStatement forStatement:
                    _ = AnalyzeLoopBody(forStatement.Body, assigned);
                    return new AnalysisState(assigned, true);
                case BoundMatchStatement matchStatement:
                    return AnalyzeMatch(matchStatement, assigned);
                case BoundLockStatement lockStatement:
                    return AnalyzeStatement(
                        lockStatement.Body,
                        MarkAssignedExpression(lockStatement.Expression, assigned));
                case BoundTryStatement tryStatement:
                    return AnalyzeTry(tryStatement, assigned);
                default:
                    return new AnalysisState(assigned, true);
            }
        }

        private AnalysisState AnalyzeLoopBody(
            BoundStatement body,
            ImmutableHashSet<ParameterSymbol> assigned)
        {
            var breakExitStates = new List<ImmutableHashSet<ParameterSymbol>>();
            _breakExitStates.Push(breakExitStates);
            try
            {
                _ = AnalyzeStatement(body, assigned);
            }
            finally
            {
                _breakExitStates.Pop();
            }

            return breakExitStates.Count == 0
                ? new AnalysisState(assigned, false)
                : new AnalysisState(breakExitStates.Aggregate(Intersect), true);
        }

        private AnalysisState AnalyzeIf(BoundIfStatement ifStatement, ImmutableHashSet<ParameterSymbol> assigned)
        {
            var (whenTrue, whenFalse) = AnalyzeCondition(ifStatement.Condition, assigned);
            var thenState = whenTrue.CompletesNormally
                ? AnalyzeStatement(ifStatement.ThenNode, whenTrue.Assigned)
                : whenTrue;
            var elseState = whenFalse.CompletesNormally && ifStatement.ElseNode is { } alternative
                ? AnalyzeStatement(alternative, whenFalse.Assigned)
                : whenFalse;
            return Merge(thenState, elseState);
        }

        private (AnalysisState WhenTrue, AnalysisState WhenFalse) AnalyzeCondition(
            BoundExpression expression, ImmutableHashSet<ParameterSymbol> assigned)
        {
            switch (expression)
            {
                case BoundLiteralExpression { Value: bool value }:
                    return (new AnalysisState(assigned, value), new AnalysisState(assigned, !value));
                case BoundParenthesizedExpression parenthesized:
                    return AnalyzeCondition(parenthesized.Expression, assigned);
                case BoundConversionExpression { IsIdentity: true } conversion:
                    return AnalyzeCondition(conversion.Expression, assigned);
                case BoundUnaryExpression { Operator.OperatorKind: BoundUnaryOperatorKind.LogicalNot } negation:
                    var operand = AnalyzeCondition(negation.Operand, assigned);
                    return (operand.WhenFalse, operand.WhenTrue);
                case BoundBinaryExpression { Operator.OperatorKind: BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr } binary:
                    var left = AnalyzeCondition(binary.Left, assigned);
                    var isAnd = binary.Operator.OperatorKind == BinaryOperatorKind.LogicalAnd;
                    var evaluateRight = isAnd ? left.WhenTrue : left.WhenFalse;
                    if (!evaluateRight.CompletesNormally)
                        return left;
                    var right = AnalyzeCondition(binary.Right, evaluateRight.Assigned);
                    // Only paths that actually evaluated the right operand inherit its assignments.
                    return isAnd
                        ? (right.WhenTrue, Merge(left.WhenFalse, right.WhenFalse))
                        : (Merge(left.WhenTrue, right.WhenTrue), right.WhenFalse);
                default:
                    var state = AnalyzeExpression(expression, assigned);
                    return (state, state);
            }
        }

        private static AnalysisState Merge(AnalysisState left, AnalysisState right)
        {
            if (!left.CompletesNormally)
                return right;
            if (!right.CompletesNormally)
                return left;
            return new AnalysisState(Intersect(left.Assigned, right.Assigned), true);
        }

        private AnalysisState AnalyzeTry(BoundTryStatement tryStatement, ImmutableHashSet<ParameterSymbol> assigned)
        {
            var completingStates = new List<ImmutableHashSet<ParameterSymbol>>();

            var tryState = AnalyzeBlock(tryStatement.TryBlock, assigned);
            if (tryState.CompletesNormally)
                completingStates.Add(tryState.Assigned);

            foreach (var catchClause in tryStatement.CatchClauses)
            {
                var catchState = AnalyzeBlock(catchClause.Block, assigned);
                if (catchState.CompletesNormally)
                    completingStates.Add(catchState.Assigned);
            }

            var completesNormally = completingStates.Count > 0;
            var afterTry = completesNormally
                ? completingStates.Aggregate(Intersect)
                : assigned;

            if (tryStatement.FinallyBlock is null)
                return new AnalysisState(afterTry, completesNormally);

            var finallyState = AnalyzeBlock(tryStatement.FinallyBlock, afterTry);
            return new AnalysisState(finallyState.Assigned, completesNormally && finallyState.CompletesNormally);
        }

        private AnalysisState AnalyzeMatch(
            BoundMatchStatement matchStatement,
            ImmutableHashSet<ParameterSymbol> assigned)
        {
            var beforeArms = MarkAssignedExpression(matchStatement.Expression, assigned);
            var completingStates = new List<ImmutableHashSet<ParameterSymbol>>();

            foreach (var arm in matchStatement.Arms)
            {
                var armState = AnalyzeExpression(arm.Expression, beforeArms);
                if (armState.CompletesNormally)
                    completingStates.Add(armState.Assigned);
            }

            if (!IsExhaustive(matchStatement))
                completingStates.Add(beforeArms);

            return completingStates.Count == 0
                ? new AnalysisState(beforeArms, false)
                : new AnalysisState(completingStates.Aggregate(Intersect), true);
        }

        private AnalysisState AnalyzeExpression(
            BoundExpression expression,
            ImmutableHashSet<ParameterSymbol> assigned)
        {
            switch (expression)
            {
                case BoundParenthesizedExpression parenthesized:
                    return AnalyzeExpression(parenthesized.Expression, assigned);
                case BoundConversionExpression conversion:
                    return AnalyzeExpression(conversion.Expression, assigned);
                case BoundIfExpression conditional:
                    var condition = AnalyzeCondition(conditional.Condition, assigned);
                    var whenTrue = condition.WhenTrue.CompletesNormally
                        ? AnalyzeExpression(conditional.ThenBranch, condition.WhenTrue.Assigned)
                        : condition.WhenTrue;
                    var whenFalse = condition.WhenFalse.CompletesNormally && conditional.ElseBranch is { } alternative
                        ? AnalyzeExpression(alternative, condition.WhenFalse.Assigned)
                        : condition.WhenFalse;
                    return Merge(whenTrue, whenFalse);
                case BoundMatchExpression match:
                    var input = AnalyzeExpression(match.Expression, assigned);
                    if (!input.CompletesNormally)
                        return input;
                    var result = new AnalysisState(input.Assigned, false);
                    foreach (var arm in match.Arms)
                    {
                        var entry = arm.Guard is { } guard
                            ? AnalyzeCondition(guard, input.Assigned).WhenTrue
                            : input;
                        if (entry.CompletesNormally)
                            result = Merge(result, AnalyzeExpression(arm.Expression, entry.Assigned));
                    }
                    // A match expression that selects no arm throws; it cannot return
                    // normally with the incoming assignment state.
                    return result;
                case BoundBlockExpression block:
                    return AnalyzeStatements(block.Statements, assigned);
                case BoundReturnExpression returnExpression:
                    return AnalyzeReturn(returnExpression.Expression, assigned);
                case BoundInvocationExpression invocation when BoundNodeFacts.IsTerminalRuntimeFault(invocation.Method):
                case BoundThrowExpression:
                    return new AnalysisState(assigned, false);
                case BoundBreakExpression:
                    if (_breakExitStates.TryPeek(out var breakExitStates))
                        breakExitStates.Add(assigned);

                    return new AnalysisState(assigned, false);
                case BoundContinueExpression:
                    return new AnalysisState(assigned, false);
                case BoundYieldExpression yieldExpression:
                    return new AnalysisState(MarkAssignedExpression(yieldExpression.Expression, assigned), true);
                case BoundRequiredResultExpression required:
                    return AnalyzeExpression(required.Operand, assigned);
                default:
                    return new AnalysisState(MarkAssignedExpression(expression, assigned), true);
            }
        }

        private AnalysisState AnalyzeReturn(
            BoundExpression? expression,
            ImmutableHashSet<ParameterSymbol> assigned)
        {
            // Evaluate the return value before checking normal method exit. A direct
            // call can assign forwarded out storage while producing that value.
            var state = expression is null
                ? new AnalysisState(assigned, true)
                : AnalyzeExpression(expression, assigned);
            if (state.CompletesNormally)
                ReportMissing(state.Assigned, _binder._methodSymbol.Locations.FirstOrDefault() ?? Location.None);
            return new AnalysisState(state.Assigned, false);
        }

        private AnalysisState AnalyzeStatements(
            IEnumerable<BoundStatement> statements,
            ImmutableHashSet<ParameterSymbol> assigned)
        {
            var current = new AnalysisState(assigned, true);
            foreach (var statement in statements)
            {
                if (!current.CompletesNormally)
                    break;

                current = AnalyzeStatement(statement, current.Assigned);
            }

            return current;
        }

        private bool IsExhaustive(BoundMatchStatement matchStatement)
        {
            var semanticModel = _binder.SemanticModel;
            if (semanticModel?.GetSyntax(matchStatement) is not MatchStatementSyntax syntax)
                return false;

            var evaluator = new MatchExhaustivenessEvaluator(
                _binder.Compilation,
                semanticModel.TryGetCachedBoundNode);
            return evaluator.Evaluate(syntax, matchStatement, default).IsExhaustive;
        }

        private bool CanCompleteNormally(BoundStatement statement)
        {
            var semanticModel = _binder.SemanticModel;
            if (semanticModel?.GetSyntax(statement) is not StatementSyntax syntax)
                return true;

            var flow = semanticModel.AnalyzeControlFlowInternal(
                new ControlFlowRegion(syntax),
                syntax,
                analyzeJumpPoints: false);
            return flow.EndPointIsReachable;
        }

        private ImmutableHashSet<ParameterSymbol> MarkAssignedExpression(BoundExpression? expression, ImmutableHashSet<ParameterSymbol> assigned)
        {
            if (expression is null)
                return assigned;

            if (expression is BoundParenthesizedExpression parenthesized)
                return MarkAssignedExpression(parenthesized.Expression, assigned);

            if (expression is BoundConversionExpression conversion)
                return MarkAssignedExpression(conversion.Expression, assigned);

            if (expression is BoundUnaryExpression unary)
                return MarkAssignedExpression(unary.Operand, assigned);

            if (expression is BoundBinaryExpression binary)
            {
                var afterLeft = MarkAssignedExpression(binary.Left, assigned);
                return binary.Operator.OperatorKind is BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr
                    ? afterLeft
                    : MarkAssignedExpression(binary.Right, afterLeft);
            }

            if (expression is BoundByRefAssignmentExpression { Reference: BoundParameterAccess parameterAccess })
                return MarkAssignedParameter(parameterAccess.Parameter, assigned);

            if (expression is BoundParameterAssignmentExpression parameterAssignment)
                return MarkAssignedParameter(parameterAssignment.Parameter, assigned);

            // A direct call evaluates to completion before the following statement.
            // An out argument assigns the forwarded storage on every normal return;
            // ref/in arguments provide no such guarantee. Do not infer this for calls
            // nested inside conditional expressions or deferred function bodies.
            if (expression is BoundInvocationExpression invocation)
            {
                var parameters = invocation.Method.Parameters.AsEnumerable();
                if (invocation.ExtensionReceiver is not null)
                    parameters = parameters.Skip(1);
                foreach (var (argument, parameter) in invocation.Arguments.Zip(parameters))
                {
                    if (parameter.RefKind != RefKind.Out)
                        continue;
                    var forwarded = argument switch
                    {
                        BoundAddressOfExpression { Symbol: ParameterSymbol symbol } => symbol,
                        BoundParameterAccess access => access.Parameter,
                        _ => null
                    };
                    if (forwarded is not null)
                        assigned = MarkAssignedParameter(forwarded, assigned);
                }
            }

            var collector = new AssignedOutParameterCollector(_outParameters, assigned);
            collector.VisitExpression(expression);
            return collector.Assigned;
        }

        private ImmutableHashSet<ParameterSymbol> MarkAssignedParameter(ParameterSymbol parameter, ImmutableHashSet<ParameterSymbol> assigned)
        {
            foreach (var outParameter in _outParameters)
            {
                if (SymbolEqualityComparer.Default.Equals(outParameter, parameter))
                    return assigned.Add(outParameter);
            }

            return assigned;
        }

        private void ReportMissing(ImmutableHashSet<ParameterSymbol> assigned, Location location)
        {
            foreach (var parameter in _outParameters)
            {
                if (!assigned.Contains(parameter))
                    _binder._diagnostics.ReportUnassignedOutParameter(parameter.Name, location);
            }
        }

        private static ImmutableHashSet<ParameterSymbol> Intersect(
            ImmutableHashSet<ParameterSymbol> left,
            ImmutableHashSet<ParameterSymbol> right)
        {
            var builder = ImmutableHashSet.CreateBuilder<ParameterSymbol>(SymbolEqualityComparer.Default);
            foreach (var parameter in left)
            {
                if (right.Contains(parameter))
                    builder.Add(parameter);
            }

            return builder.ToImmutable();
        }

        private readonly record struct AnalysisState(ImmutableHashSet<ParameterSymbol> Assigned, bool CompletesNormally);
    }

    private sealed class AssignedOutParameterCollector : BoundTreeWalker
    {
        private readonly ImmutableArray<ParameterSymbol> _outParameters;

        public AssignedOutParameterCollector(
            ImmutableArray<ParameterSymbol> outParameters,
            ImmutableHashSet<ParameterSymbol> assigned)
        {
            _outParameters = outParameters;
            Assigned = assigned;
        }

        public ImmutableHashSet<ParameterSymbol> Assigned { get; private set; }

        public override void VisitParameterAssignmentExpression(BoundParameterAssignmentExpression node)
        {
            base.VisitParameterAssignmentExpression(node);
            Mark(node.Parameter);
        }

        public override void VisitByRefAssignmentExpression(BoundByRefAssignmentExpression node)
        {
            base.VisitByRefAssignmentExpression(node);
            if (node.Reference is BoundParameterAccess parameterAccess)
                Mark(parameterAccess.Parameter);
        }

        public override void VisitFunctionExpression(BoundFunctionExpression node)
        {
        }

        private void Mark(ParameterSymbol parameter)
        {
            foreach (var outParameter in _outParameters)
            {
                if (SymbolEqualityComparer.Default.Equals(outParameter, parameter))
                {
                    Assigned = Assigned.Add(outParameter);
                    break;
                }
            }
        }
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
