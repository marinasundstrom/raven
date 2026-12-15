using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    protected override BoundStatement BindExpressionStatement(
        ExpressionStatementSyntax expressionStmt,
        TypeSymbol? contextualTargetType = null,
        bool preserveValue = false)
    {
        if (expressionStmt.Expression is FreestandingMacroExpressionSyntax { TokenTree: not null } macroExpression)
        {
            var expansion = GetFreestandingMacroExpansion(macroExpression);
            if (expansion?.Statement is not { } expansionStatement)
                return new BoundExpressionStatement(ErrorExpression(reason: BoundExpressionReason.NotFound));

            SemanticModel.RegisterMacroReplacementSyntaxTree(macroExpression, expansionStatement);
            var boundStatement = BindStatement(expansionStatement);
            CacheBoundNode(expansionStatement, boundStatement);
            return boundStatement;
        }

        var isImplicitReturnTarget =
            _containingSymbol is MethodSymbol &&
            expressionStmt.Parent switch
            {
                BlockStatementSyntax blockStatement => IsImplicitReturnTarget(blockStatement, expressionStmt),
                BlockSyntax blockExpression => IsImplicitReturnTarget(blockExpression, expressionStmt),
                _ => false
            };

        // Expression blocks reparse trailing conditionals as expressions. When
        // this block is used as statements, bind their branches for effects only.
        if (!preserveValue && !isImplicitReturnTarget &&
            expressionStmt.Expression is IfExpressionSyntax or IfPatternExpressionSyntax)
        {
            return ExpressionToStatement(BindDiscardedBranchExpression(expressionStmt.Expression));
        }

        var expressionTargetType = contextualTargetType ??
            (isImplicitReturnTarget && _containingSymbol is MethodSymbol method
                ? GetReturnTargetType(method)
                : null);

        if (expressionTargetType is not null)
        {
            // A value-bearing expression may already have been queried without its surrounding
            // context. Force the contextual path so target-typed union cases don't degrade into
            // open-generic fallbacks.
            RemoveCachedBoundNode(expressionStmt.Expression);
        }

        var expr = expressionTargetType is not null
            ? BindExpressionWithTargetType(expressionStmt.Expression, expressionTargetType)
            : BindExpression(expressionStmt.Expression, allowReturn: true);

        var valueExpression = expr;
        while (valueExpression is BoundParenthesizedExpression parenthesized)
            valueExpression = parenthesized.Expression;

        if (valueExpression is BoundTypeExpression { Type: not NullTypeSymbol } typeExpression)
        {
            _diagnostics.ReportTypeUsedAsValue(typeExpression.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), expressionStmt.Expression.GetLocation());
            expr = ErrorExpression(reason: BoundExpressionReason.OtherError);
            CacheBoundNode(expressionStmt.Expression, expr);
        }

        if (isImplicitReturnTarget && _containingSymbol is MethodSymbol implicitReturnMethod)
        {
            var targetType = GetReturnTargetType(implicitReturnMethod);
            if (ReportStructUnionReturnMayBeDefault(targetType, expr, expressionStmt.Expression))
            {
                expr = new BoundErrorExpression(targetType, null, BoundExpressionReason.OtherError);
            }
        }

        if (expr is BoundMethodGroupExpression methodGroup && methodGroup.GetConvertedType() is null)
        {
            expr = ReportMethodGroupRequiresDelegate(methodGroup, expressionStmt.Expression);
            CacheBoundNode(expressionStmt.Expression, expr);
        }

        return preserveValue ? new BoundExpressionStatement(expr) : ExpressionToStatement(expr);
    }

    private BoundExpression BindDiscardedBranchExpression(ExpressionSyntax syntax)
    {
        var expression = syntax switch
        {
            IfExpressionSyntax conditional => BindIfExpression(conditional, discardValue: true),
            IfPatternExpressionSyntax conditional => BindIfPatternExpression(conditional, discardValue: true),
            BlockSyntax block => BindBlock(block, allowReturn: true, isExpressionContext: false),
            _ => BindExpression(syntax, allowReturn: true)
        };

        // Discarding a value changes the enclosing control flow, not the
        // intrinsic type reported for the original invocation or expression.
        CacheBoundNode(syntax, expression);
        // A terminal branch has no value to discard. Appending unit would
        // hide the exit from enclosing match and implicit-return analysis.
        if (expression.Type?.SpecialType is SpecialType.System_Unit or SpecialType.System_Void ||
            BoundNodeFacts.IsAbruptExpression(expression))
            return expression;

        return new BoundBlockExpression(
            [ExpressionToStatement(expression), new BoundExpressionStatement(BoundFactory.UnitExpression())],
            Compilation.GetSpecialType(SpecialType.System_Unit));
    }

    private static bool IsEarlyExitStatement(StatementSyntax statement)
    {
        return statement switch
        {
            ReturnStatementSyntax or
            MacroExpansionStatementSyntax { Keyword.ValueText: "expand" } or
            ExpressionStatementSyntax
            {
                Expression: MacroExpansionExpressionSyntax { Keyword.ValueText: "expand" }
            } or
            ThrowStatementSyntax or
            BreakStatementSyntax or
            ContinueStatementSyntax => true,
            BlockStatementSyntax block when block.Statements.Count > 0 => IsEarlyExitStatement(block.Statements[^1]),
            IfStatementSyntax { ElseClause: { } elseClause } ifStatement =>
                IsEarlyExitStatement(ifStatement.ThenStatement) &&
                IsEarlyExitStatement(elseClause.Statement),
            _ => false
        };
    }

    protected override bool HasLockMethods => Compilation.GetLockMethods() is not null;

    protected override MethodSymbol? ResolveLocalFunction(FunctionStatementSyntax function)
        => (SemanticModel.GetBinder(function, this) as FunctionBinder)?.GetMethodSymbol();

    protected override SourceNamedTypeSymbol ResolveLocalType(TypeDeclarationStatementSyntax statement)
        => SemanticModel.EnsureLocalTypeDeclarationBound(statement.Declaration, this);

    protected override void ReportUnreachableStatements(SyntaxNode block)
    {
        if (!SemanticModel.IsCollectingBindingDiagnosticsForCurrentFlow)
            return;

        var controlFlow = block switch
        {
            BlockStatementSyntax statementBlock => SemanticModel.AnalyzeControlFlowInternal(new ControlFlowRegion(statementBlock), statementBlock, analyzeJumpPoints: false),
            BlockSyntax expressionBlock when expressionBlock.Statements.Count > 0 => SemanticModel.AnalyzeControlFlowInternal(expressionBlock, analyzeJumpPoints: false),
            _ => null
        };

        if (controlFlow is not { Succeeded: true })
            return;

        foreach (var statement in controlFlow.UnreachableStatements)
            _diagnostics.ReportUnreachableCodeDetected(statement.GetLocation());
    }

    private BoundStatement BindForStatement(ForStatementSyntax forStmt)
    {
        var semanticModel = SemanticModel;
        var loopBinder = semanticModel is null || forStmt.SyntaxTree is null
            ? this
            : semanticModel.GetBinder(forStmt, this) as BlockBinder ?? this;
        using var loopExecutionScope = EnterNestedBinderExecutionScope(loopBinder);
        BoundExpression collection;
        ForIterationInfo iteration;
        var isAwaitFor = forStmt.AwaitKeyword.Kind == SyntaxKind.AwaitKeyword;

        if (isAwaitFor && !IsAwaitExpressionAllowed())
            _diagnostics.ReportAwaitExpressionRequiresAsyncContext(forStmt.AwaitKeyword.GetLocation());

        if (!isAwaitFor && forStmt.Expression is RangeExpressionSyntax rangeSyntax)
        {
            (collection, iteration) = loopBinder.BindForRangeIteration(forStmt, rangeSyntax);
            CacheBoundNode(forStmt.Expression, collection);
        }
        else
        {
            collection = BindExpression(forStmt.Expression);
            iteration = isAwaitFor
                ? ClassifyAwaitForIteration(collection, forStmt.Expression)
                : ClassifyForIteration(collection, forStmt.Expression);
            CacheBoundNode(forStmt.Expression, collection);

            if (forStmt.ByKeyword.Kind == SyntaxKind.ByKeyword)
                _diagnostics.ReportRangeForLoopByClauseRequiresRange(forStmt.ByKeyword.GetLocation());
        }

        LocalSymbol? local = null;
        BoundStatement body;

        switch (forStmt.Target)
        {
            case null:
                body = loopBinder.BindStatementInLoop(forStmt.Body);
                break;

            case DiscardPatternSyntax:
                body = loopBinder.BindStatementInLoop(forStmt.Body);
                break;

            case IdentifierNameSyntax identifierName:
                local = loopBinder.BindForSimpleIterationTarget(
                    forStmt,
                    identifierName.Identifier,
                    typeAnnotation: null,
                    declaringSyntax: forStmt,
                    iteration.ElementType);
                body = loopBinder.BindStatementInLoop(forStmt.Body);
                break;

            case VariablePatternSyntax variablePattern
                when TryGetTypedForSimpleIterationTarget(variablePattern, out var singleDesignation, out var typeAnnotation):
                local = loopBinder.BindForSimpleIterationTarget(
                    forStmt,
                    singleDesignation.Identifier,
                    typeAnnotation,
                    singleDesignation,
                    iteration.ElementType);
                body = loopBinder.BindStatementInLoop(forStmt.Body);
                break;

            case PatternSyntax patternSyntax:
                local = loopBinder.CreateLocalSymbol(forStmt, $"__forPattern{loopBinder._tempCounter++}", isMutable: false, iteration.ElementType);
                var inlineBindingKeyword = FindFirstInlinePatternBindingKeyword(patternSyntax);
                if (inlineBindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword &&
                    forStmt.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
                {
                    loopBinder._diagnostics.ReportPatternDeclarationBindingKeywordConflict(
                        forStmt.BindingKeyword.Text,
                        inlineBindingKeyword.Text,
                        inlineBindingKeyword.GetLocation());
                }

                var previousBindingKeyword = loopBinder._ambientPatternDeclarationBindingKeyword;
                loopBinder._ambientPatternDeclarationBindingKeyword = forStmt.BindingKeyword.Kind;
                BoundPattern pattern;
                try
                {
                    pattern = loopBinder.BindPattern(patternSyntax, iteration.ElementType);
                }
                finally
                {
                    loopBinder._ambientPatternDeclarationBindingKeyword = previousBindingKeyword;
                }

                var loweredBody = loopBinder.BindStatementInLoop(forStmt.Body);
                var condition = new BoundIsPatternExpression(new BoundLocalAccess(local), pattern, Compilation.GetSpecialType(SpecialType.System_Boolean));
                body = new BoundIfStatement(condition, loweredBody);
                break;

            default:
                _diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(forStmt.Target.GetLocation());
                body = loopBinder.BindStatementInLoop(forStmt.Body);
                break;
        }

        return new BoundForStatement(local, iteration, collection, body);
    }

    private SourceLocalSymbol? BindForSimpleIterationTarget(
        ForStatementSyntax forStmt,
        SyntaxToken identifier,
        TypeAnnotationClauseSyntax? typeAnnotation,
        SyntaxNode declaringSyntax,
        TypeSymbol elementType)
    {
        if (forStmt.BindingKeyword.Kind == SyntaxKind.VarKeyword)
        {
            _diagnostics.ReportForIdentifierBindingKeywordMustBeValOrLet(
                identifier.ValueText,
                forStmt.BindingKeyword.GetLocation());
        }

        var localType = BindForIterationTargetType(typeAnnotation, elementType);
        if (string.IsNullOrEmpty(identifier.ValueText) || identifier.Text == "_")
            return null;

        var local = CreateLocalSymbol(declaringSyntax, identifier.ValueText, isMutable: false, localType);
        if (declaringSyntax is SingleVariableDesignationSyntax singleDesignation)
            CacheBoundNode(singleDesignation, new BoundSingleVariableDesignator(local));

        return local;
    }

    private TypeSymbol BindForIterationTargetType(TypeAnnotationClauseSyntax? typeAnnotation, TypeSymbol elementType)
    {
        var normalizedElementType = TypeSymbolNormalization.NormalizeForInference(elementType);
        if (typeAnnotation is null)
            return normalizedElementType.TypeKind == TypeKind.Error ? Compilation.ErrorTypeSymbol : normalizedElementType;

        var declaredType = ResolveTypeSyntaxOrError(typeAnnotation.Type);
        declaredType = EnsureTypeAccessible(declaredType, typeAnnotation.Type.GetLocation());
        declaredType = EnsureTypeValidForStorageLocation(declaredType, typeAnnotation.Type.GetLocation());

        var sourceType = normalizedElementType.UnwrapLiteralType() ?? normalizedElementType;
        if (declaredType.TypeKind != TypeKind.Error &&
            sourceType.TypeKind != TypeKind.Error &&
            !IsAssignable(declaredType, sourceType, out _))
        {
            ReportCannotAssignFromTypeToType(sourceType, declaredType, typeAnnotation.Type.GetLocation());
            return Compilation.ErrorTypeSymbol;
        }

        return declaredType;
    }

    private static bool TryGetTypedForSimpleIterationTarget(
        VariablePatternSyntax variablePattern,
        out SingleVariableDesignationSyntax singleDesignation,
        out TypeAnnotationClauseSyntax typeAnnotation)
    {
        if (variablePattern is
            {
                BindingKeyword.Kind: SyntaxKind.None,
                Designation: TypedVariableDesignationSyntax
                {
                    Designation: SingleVariableDesignationSyntax single,
                    TypeAnnotation: { } annotation
                }
            })
        {
            singleDesignation = single;
            typeAnnotation = annotation;
            return true;
        }

        singleDesignation = null!;
        typeAnnotation = null!;
        return false;
    }

    private (BoundExpression Collection, ForIterationInfo Iteration) BindForRangeIteration(ForStatementSyntax forStatement, RangeExpressionSyntax rangeSyntax)
    {
        var start = BindForRangeBoundary(rangeSyntax.LeftExpression);
        if (start is BoundErrorExpression)
        {
            var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
        }

        var end = BindForRangeBoundary(rangeSyntax.RightExpression);
        if (end is BoundErrorExpression)
        {
            var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
        }

        if (end is null)
        {
            _diagnostics.ReportRangeForLoopRequiresEnd(rangeSyntax.GetLocation());
            var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
        }

        var endType = TypeSymbolNormalization.NormalizeForInference(end.Type ?? Compilation.ErrorTypeSymbol);
        var startType = TypeSymbolNormalization.NormalizeForInference(start?.Type ?? endType);

        if (!TryInferBestCommonType(startType, endType, out var elementType))
        {
            ReportCannotConvertFromTypeToType(
                startType.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
                endType.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
                rangeSyntax.GetLocation());
            var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
        }

        elementType = elementType.UnwrapLiteralType() ?? elementType;
        if (!IsSupportedForRangeLoopType(elementType))
        {
            ReportCannotConvertFromTypeToType(
                elementType.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
                Compilation.GetSpecialType(SpecialType.System_Int32).ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
                rangeSyntax.GetLocation());
            var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
        }

        var startValue = start ?? CreateZeroForRangeLoop(elementType);
        if (!TryConvertForRangeBoundary(startValue, elementType, rangeSyntax.LeftExpression ?? rangeSyntax, out var convertedStart))
        {
            var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
        }

        if (!TryConvertForRangeBoundary(end, elementType, rangeSyntax.RightExpression!, out var convertedEnd))
        {
            var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
        }

        BoundExpression convertedStep;
        if (forStatement.ByKeyword.Kind == SyntaxKind.ByKeyword)
        {
            var stepSyntax = forStatement.StepExpression;
            if (stepSyntax is null)
            {
                _diagnostics.ReportRangeForLoopStepCannotBeZero(forStatement.ByKeyword.GetLocation());
                var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
                return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
            }

            var step = BindExpression(stepSyntax);
            if (step is BoundErrorExpression)
            {
                var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
                return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
            }

            if (!TryConvertForRangeBoundary(step, elementType, stepSyntax, out convertedStep))
            {
                var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
                return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
            }
        }
        else
        {
            convertedStep = CreateOneForRangeLoop(elementType);
        }

        if (IsRangeStepConstantZero(convertedStep))
        {
            _diagnostics.ReportRangeForLoopStepCannotBeZero(
                (forStatement.StepExpression ?? forStatement.ByKeyword.Parent ?? forStatement).GetLocation());
            var error = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            return (error, ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol));
        }

        var range = new BoundRangeExpression(
            new BoundIndexExpression(convertedStart, isFromEnd: false, GetIndexType()),
            new BoundIndexExpression(convertedEnd, isFromEnd: false, GetIndexType()),
            GetRangeType(),
            rangeSyntax.EqualsToken.Kind != SyntaxKind.EqualsToken);

        return (
            range,
            ForIterationInfo.ForRange(
                elementType,
                convertedStart,
                convertedEnd,
                convertedStep,
                range,
                rangeUpperExclusive: range.IsUpperExclusive));
    }

    private ForIterationInfo ClassifyForIteration(BoundExpression collection, ExpressionSyntax iterationSyntax)
    {
        var collectionType = collection.Type;
        if (collectionType?.ContainsErrorType() == true)
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);

        if (collection is BoundRangeExpression range)
        {
            var rangeIteration = ClassifyRangeIteration(range, iterationSyntax);
            if (rangeIteration is not null)
                return rangeIteration;
        }

        if (collectionType is ArrayTypeSymbol arrayType)
            return ForIterationInfo.ForArray(arrayType);

        if (Compilation.Options.RuntimeIterationContract is { } contract)
        {
            var reason = "missing collection type";
            if (collectionType is not null && TryClassifyTargetIteration(collectionType, contract, out var targetIteration, out reason))
                return targetIteration;
            _diagnostics.Report(Diagnostic.Create(s_invalidRuntimeIterationContract, iterationSyntax.GetLocation(),
                contract.IterableTypeName, reason));
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        }

        if (collectionType is not null &&
            TryClassifyForEnumerator(collectionType, out var iteration))
        {
            return iteration;
        }

        var enumerableType = Compilation.GetSpecialType(SpecialType.System_Collections_IEnumerable);
        ReportCannotConvertFromTypeToType(
            collectionType ?? Compilation.ErrorTypeSymbol,
            enumerableType,
            iterationSyntax.GetLocation());

        return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
    }

    private ForIterationInfo ClassifyAwaitForIteration(BoundExpression collection, ExpressionSyntax iterationSyntax)
    {
        var collectionType = collection.Type;
        if (collectionType?.ContainsErrorType() == true)
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);

        if (Compilation.Options.RuntimeIterationContract is { Async: { } selected } contract)
        {
            var reason = "missing collection type";
            if (collectionType is not null && TryClassifyTargetIteration(collectionType, contract, out var targetIteration, out reason, async: true))
                return targetIteration;
            _diagnostics.Report(Diagnostic.Create(s_invalidRuntimeIterationContract, iterationSyntax.GetLocation(),
                selected.IterableTypeName, reason));
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        }

        if (collectionType is not null &&
            TryClassifyAwaitForEnumerator(collectionType, out var iteration))
        {
            return iteration;
        }

        var objectType = Compilation.GetSpecialType(SpecialType.System_Object);
        var asyncEnumerableDefinition = Compilation.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerable`1") as NamedTypeSymbol;
        var asyncEnumerableType = asyncEnumerableDefinition is not null
            ? (TypeSymbol)asyncEnumerableDefinition.Construct(objectType)
            : Compilation.ErrorTypeSymbol;

        ReportCannotConvertFromTypeToType(
            collectionType ?? Compilation.ErrorTypeSymbol,
            asyncEnumerableType,
            iterationSyntax.GetLocation());

        return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
    }

    private bool TryClassifyAwaitForEnumerator(TypeSymbol collectionType, out ForIterationInfo iteration)
    {
        if (Compilation.Options.RuntimeIterationContract is { Async: not null } contract)
            return TryClassifyTargetIteration(collectionType, contract, out iteration, out _, async: true);
        if (collectionType is NamedTypeSymbol namedType)
        {
            if (TryClassifyAsyncPatternGetEnumerator(namedType, out iteration))
                return true;

            if (TryClassifyAsyncEnumerableInterface(namedType, out iteration))
                return true;
        }

        if (collectionType is TypeParameterSymbol typeParameter)
        {
            foreach (var constraintType in typeParameter.ConstraintTypes)
            {
                if (TryClassifyAwaitForEnumerator(constraintType, out iteration))
                    return true;
            }
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryClassifyAsyncPatternGetEnumerator(
        NamedTypeSymbol receiverType,
        out ForIterationInfo iteration)
    {
        foreach (var getAsyncEnumerator in receiverType
                     .GetMembers("GetAsyncEnumerator")
                     .OfType<MethodSymbol>()
                     .Where(static method => !method.IsStatic))
        {
            if (!IsSymbolAccessible(getAsyncEnumerator))
                continue;

            if (!CanInvokeAsyncEnumeratorFactoryWithoutArguments(getAsyncEnumerator))
                continue;

            if (!TryResolveAsyncEnumeratorMembers(getAsyncEnumerator.ReturnType, out var moveNextAsyncMethod, out var currentGetter, out var disposeAsyncMethod))
                continue;

            iteration = ForIterationInfo.ForAsync(
                currentGetter.ReturnType,
                getAsyncEnumerator,
                moveNextAsyncMethod,
                currentGetter,
                disposeAsyncMethod,
                BindAsyncFactoryArguments(getAsyncEnumerator));
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryClassifyAsyncEnumerableInterface(NamedTypeSymbol collectionType, out ForIterationInfo iteration)
    {
        if (!TryGetGenericAsyncEnumerableInterface(collectionType, out var asyncEnumerableInterface))
        {
            iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
            return false;
        }

        foreach (var getAsyncEnumeratorMethod in asyncEnumerableInterface
                     .GetMembers("GetAsyncEnumerator")
                     .OfType<MethodSymbol>()
                     .Where(static method => !method.IsStatic))
        {
            if (!CanInvokeAsyncEnumeratorFactoryWithoutArguments(getAsyncEnumeratorMethod))
                continue;

            if (!TryResolveAsyncEnumeratorMembers(getAsyncEnumeratorMethod.ReturnType, out var moveNextAsyncMethod, out var currentGetter, out var disposeAsyncMethod))
                continue;

            var elementType = asyncEnumerableInterface.TypeArguments.Length == 1
                ? asyncEnumerableInterface.TypeArguments[0]
                : currentGetter.ReturnType;

            iteration = ForIterationInfo.ForAsync(
                elementType,
                getAsyncEnumeratorMethod,
                moveNextAsyncMethod,
                currentGetter,
                disposeAsyncMethod,
                BindAsyncFactoryArguments(getAsyncEnumeratorMethod));
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryResolveAsyncEnumeratorMembers(
        TypeSymbol enumeratorType,
        out MethodSymbol moveNextAsyncMethod,
        out MethodSymbol currentGetter,
        out MethodSymbol? disposeAsyncMethod)
    {
        moveNextAsyncMethod = null!;
        currentGetter = null!;
        disposeAsyncMethod = null;

        if (enumeratorType is not NamedTypeSymbol namedEnumerator)
            return false;

        foreach (var method in namedEnumerator.GetMembers("MoveNextAsync").OfType<MethodSymbol>())
        {
            if (method.IsStatic || method.Parameters.Length != 0)
                continue;

            if (!IsAsyncMoveNextReturnType(method.ReturnType))
                continue;

            if (TryResolveEnumeratorCurrentGetter(namedEnumerator, out currentGetter))
            {
                moveNextAsyncMethod = method;
                disposeAsyncMethod = TryResolveAsyncDisposeMethod(namedEnumerator);
                return true;
            }
        }

        foreach (var interfaceType in namedEnumerator.AllInterfaces.OfType<NamedTypeSymbol>())
        {
            foreach (var method in interfaceType.GetMembers("MoveNextAsync").OfType<MethodSymbol>())
            {
                if (method.IsStatic || method.Parameters.Length != 0)
                    continue;

                if (!IsAsyncMoveNextReturnType(method.ReturnType))
                    continue;

                if (TryResolveEnumeratorCurrentGetter(interfaceType, out currentGetter))
                {
                    moveNextAsyncMethod = method;
                    disposeAsyncMethod = TryResolveAsyncDisposeMethod(interfaceType) ?? TryResolveAsyncDisposeMethod(namedEnumerator);
                    return true;
                }
            }
        }

        return false;
    }

    private bool IsAsyncMoveNextReturnType(TypeSymbol returnType)
    {
        if (!AwaitablePattern.TryFind(returnType, IsSymbolAccessible, out var awaitable, out _, out _))
            return false;

        return awaitable.GetResultMethod.ReturnType.SpecialType == SpecialType.System_Boolean;
    }

    private ImmutableArray<BoundExpression> BindAsyncFactoryArguments(MethodSymbol method)
    {
        var parameters = method.Parameters;
        if (parameters.IsEmpty)
            return default;

        var arguments = ImmutableArray.CreateBuilder<BoundExpression>(parameters.Length);
        foreach (var parameter in parameters)
        {
            arguments.Add(parameter.HasExplicitDefaultValue
                ? CreateOptionalArgument(parameter)
                : new BoundDefaultValueExpression(parameter.Type));
        }
        return arguments.MoveToImmutable();
    }

    private static bool CanInvokeAsyncEnumeratorFactoryWithoutArguments(MethodSymbol method)
    {
        if (method.Parameters.Length == 0)
            return true;

        return method.Parameters.All(static p => p.IsOptional);
    }

    private MethodSymbol? TryResolveAsyncDisposeMethod(NamedTypeSymbol enumeratorType)
    {
        foreach (var method in new[] { enumeratorType }.Concat(enumeratorType.AllInterfaces).SelectMany(type => type.GetMembers("DisposeAsync")).OfType<MethodSymbol>())
        {
            if (method.IsStatic || method.Parameters.Length != 0)
                continue;

            if (!IsSymbolAccessible(method))
                continue;

            if (AwaitablePattern.TryFind(method.ReturnType, IsSymbolAccessible, out _, out _, out _))
                return method;
        }

        return null;
    }

    private ForIterationInfo? ClassifyRangeIteration(BoundRangeExpression range, ExpressionSyntax iterationSyntax)
    {
        var end = range.Right;

        if (end is null)
        {
            _diagnostics.ReportRangeForLoopRequiresEnd(iterationSyntax.GetLocation());
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        }

        var start = range.Left ?? CreateZeroIndex();

        if (start.IsFromEnd || end.IsFromEnd)
        {
            _diagnostics.ReportRangeForLoopFromEndNotSupported(iterationSyntax.GetLocation());
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        }

        var normalizedRange = range.Left is null
            ? new BoundRangeExpression(start, end, range.Type, range.IsUpperExclusive)
            : range;

        return ForIterationInfo.ForRange(
            Compilation.GetSpecialType(SpecialType.System_Int32),
            normalizedRange.Left!.Value,
            normalizedRange.Right!.Value,
            CreateOneForRangeLoop(Compilation.GetSpecialType(SpecialType.System_Int32)),
            normalizedRange,
            rangeUpperExclusive: normalizedRange.IsUpperExclusive);
    }

    private BoundExpression? BindForRangeBoundary(ExpressionSyntax? endpointSyntax)
    {
        if (endpointSyntax is null || endpointSyntax.IsMissing)
            return null;

        var bound = BindExpression(endpointSyntax);
        if (IsErrorExpression(bound))
            return bound;

        if (bound is BoundIndexExpression index)
        {
            if (index.IsFromEnd)
            {
                _diagnostics.ReportRangeForLoopFromEndNotSupported(endpointSyntax.GetLocation());
                return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            }

            return index.Value;
        }

        return bound;
    }

    private bool TryConvertForRangeBoundary(
        BoundExpression boundary,
        TypeSymbol targetType,
        SyntaxNode diagnosticNode,
        out BoundExpression convertedBoundary)
    {
        convertedBoundary = boundary;

        if (!ShouldAttemptConversion(boundary))
            return true;

        if (!IsAssignable(targetType, boundary, out var conversion))
        {
            ReportCannotConvertFromTypeToType(
                (boundary.Type ?? Compilation.ErrorTypeSymbol).ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
                targetType.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
                diagnosticNode.GetLocation());
            convertedBoundary = ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
            return false;
        }

        convertedBoundary = ApplyConversion(boundary, targetType, conversion, diagnosticNode);
        return !IsErrorExpression(convertedBoundary);
    }

    private BoundExpression CreateZeroForRangeLoop(TypeSymbol targetType)
    {
        targetType = targetType.UnwrapLiteralType() ?? targetType;

        object value = targetType.SpecialType switch
        {
            SpecialType.System_Byte => (byte)0,
            SpecialType.System_SByte => (sbyte)0,
            SpecialType.System_Int16 => (short)0,
            SpecialType.System_UInt16 => (ushort)0,
            SpecialType.System_Int32 => 0,
            SpecialType.System_UInt32 => 0u,
            SpecialType.System_Int64 => 0L,
            SpecialType.System_UInt64 => 0UL,
            SpecialType.System_Char => '\0',
            SpecialType.System_Single => 0f,
            SpecialType.System_Double => 0d,
            SpecialType.System_Decimal => 0m,
            _ => 0
        };

        var kind = targetType.SpecialType == SpecialType.System_Char
            ? BoundLiteralExpressionKind.CharLiteral
            : BoundLiteralExpressionKind.NumericLiteral;

        return new BoundLiteralExpression(kind, value, targetType);
    }

    private BoundExpression CreateOneForRangeLoop(TypeSymbol targetType)
    {
        targetType = targetType.UnwrapLiteralType() ?? targetType;

        object value = targetType.SpecialType switch
        {
            SpecialType.System_Byte => (byte)1,
            SpecialType.System_SByte => (sbyte)1,
            SpecialType.System_Int16 => (short)1,
            SpecialType.System_UInt16 => (ushort)1,
            SpecialType.System_Int32 => 1,
            SpecialType.System_UInt32 => 1u,
            SpecialType.System_Int64 => 1L,
            SpecialType.System_UInt64 => 1UL,
            SpecialType.System_Char => (char)1,
            SpecialType.System_Single => 1f,
            SpecialType.System_Double => 1d,
            SpecialType.System_Decimal => 1m,
            _ => 1
        };

        var kind = targetType.SpecialType == SpecialType.System_Char
            ? BoundLiteralExpressionKind.CharLiteral
            : BoundLiteralExpressionKind.NumericLiteral;

        return new BoundLiteralExpression(kind, value, targetType);
    }

    private static bool IsRangeStepConstantZero(BoundExpression step)
    {
        if (step is not BoundLiteralExpression literal)
            return false;

        return literal.Value switch
        {
            byte v => v == 0,
            sbyte v => v == 0,
            short v => v == 0,
            ushort v => v == 0,
            int v => v == 0,
            uint v => v == 0,
            long v => v == 0,
            ulong v => v == 0,
            float v => v == 0f,
            double v => v == 0d,
            decimal v => v == 0m,
            char v => v == '\0',
            _ => false
        };
    }

    private static bool IsSupportedForRangeLoopType(TypeSymbol type)
    {
        type = type.UnwrapLiteralType() ?? type;

        return type.SpecialType switch
        {
            SpecialType.System_Byte => true,
            SpecialType.System_SByte => true,
            SpecialType.System_Int16 => true,
            SpecialType.System_UInt16 => true,
            SpecialType.System_Int32 => true,
            SpecialType.System_UInt32 => true,
            SpecialType.System_Int64 => true,
            SpecialType.System_UInt64 => true,
            SpecialType.System_Char => true,
            SpecialType.System_Single => true,
            SpecialType.System_Double => true,
            SpecialType.System_Decimal => true,
            _ => false
        };
    }

    private BoundIndexExpression CreateZeroIndex()
    {
        var intType = Compilation.GetSpecialType(SpecialType.System_Int32);
        var zero = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0, intType);
        return new BoundIndexExpression(zero, isFromEnd: false, GetIndexType());
    }

    private bool TryClassifyForEnumerator(TypeSymbol collectionType, out ForIterationInfo iteration)
    {
        if (collectionType is NamedTypeSymbol namedType)
        {
            if ((IsGenericIEnumerableType(namedType) ||
                 namedType.SpecialType == SpecialType.System_Collections_IEnumerable) &&
                TryClassifyEnumerableInterface(namedType, out iteration))
            {
                return true;
            }

            if (TryClassifyPatternGetEnumerator(namedType, includeExtensions: false, out iteration))
                return true;

            if (TryClassifyPatternGetEnumerator(namedType, includeExtensions: true, out iteration))
                return true;

            if (TryClassifyEnumerableInterface(namedType, out iteration))
                return true;
        }

        if (collectionType is TypeParameterSymbol typeParameter)
        {
            foreach (var constraintType in typeParameter.ConstraintTypes)
            {
                if (TryClassifyForEnumerator(constraintType, out iteration))
                    return true;
            }
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryClassifyPatternGetEnumerator(
        NamedTypeSymbol receiverType,
        bool includeExtensions,
        out ForIterationInfo iteration)
    {
        var objectType = Compilation.GetSpecialType(SpecialType.System_Object);
        ForIterationInfo? fallbackIteration = null;

        IEnumerable<MethodSymbol> candidates = includeExtensions
            ? LookupExtensionMethods("GetEnumerator", receiverType)
            : receiverType
                .GetMembers("GetEnumerator")
                .OfType<MethodSymbol>()
                .Where(static method => !method.IsStatic);

        foreach (var getEnumerator in candidates)
        {
            if (!IsSymbolAccessible(getEnumerator))
                continue;

            if (includeExtensions)
            {
                if (!getEnumerator.IsExtensionMethod || getEnumerator.Parameters.Length != 1)
                    continue;
            }
            else if (getEnumerator.Parameters.Length != 0)
            {
                continue;
            }

            if (!TryResolveEnumeratorMembers(getEnumerator.ReturnType, out var moveNextMethod, out var currentGetter))
                continue;

            var candidateIteration = CreatePatternIteration(getEnumerator, moveNextMethod, currentGetter);
            if (!SymbolEqualityComparer.Default.Equals(candidateIteration.ElementType, objectType))
            {
                iteration = candidateIteration;
                return true;
            }

            fallbackIteration ??= candidateIteration;
        }

        if (fallbackIteration is not null)
        {
            iteration = fallbackIteration;
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryClassifyEnumerableInterface(NamedTypeSymbol collectionType, out ForIterationInfo iteration)
    {
        if (TryGetGenericEnumerableInterface(collectionType, out var genericEnumerable) &&
            TryResolveInterfaceEnumeratorPattern(genericEnumerable, out iteration))
        {
            return true;
        }

        var nonGenericEnumerable = Compilation.GetSpecialType(SpecialType.System_Collections_IEnumerable);
        if (nonGenericEnumerable is NamedTypeSymbol nonGenericEnumerableInterface &&
            ImplementsInterface(collectionType, nonGenericEnumerableInterface) &&
            TryResolveInterfaceEnumeratorPattern(nonGenericEnumerableInterface, out iteration))
        {
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private bool TryResolveInterfaceEnumeratorPattern(
        NamedTypeSymbol enumerableInterface,
        out ForIterationInfo iteration)
    {
        var objectType = Compilation.GetSpecialType(SpecialType.System_Object);
        ForIterationInfo? fallbackIteration = null;

        foreach (var getEnumeratorMethod in enumerableInterface
                     .GetMembers("GetEnumerator")
                     .OfType<MethodSymbol>()
                     .Where(static method => !method.IsStatic && method.Parameters.Length == 0))
        {
            if (!TryResolveEnumeratorMembers(getEnumeratorMethod.ReturnType, out var moveNextMethod, out var currentGetter))
                continue;

            ForIterationInfo candidateIteration;
            if (IsGenericIEnumerableType(enumerableInterface) &&
                enumerableInterface.TypeArguments.Length == 1 &&
                enumerableInterface.TypeArguments[0].TypeKind != TypeKind.Error &&
                getEnumeratorMethod.ReturnType is NamedTypeSymbol enumeratorInterface)
            {
                candidateIteration = ForIterationInfo.ForGeneric(
                    enumerableInterface,
                    enumeratorInterface,
                    getEnumeratorMethod,
                    moveNextMethod,
                    currentGetter);
            }
            else
            {
                candidateIteration = ForIterationInfo.ForNonGeneric(
                    currentGetter.ReturnType,
                    getEnumeratorMethod,
                    moveNextMethod,
                    currentGetter);
            }

            if (!SymbolEqualityComparer.Default.Equals(candidateIteration.ElementType, objectType))
            {
                iteration = candidateIteration;
                return true;
            }

            fallbackIteration ??= candidateIteration;
        }

        if (fallbackIteration is not null)
        {
            iteration = fallbackIteration;
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }

    private ForIterationInfo CreatePatternIteration(
        MethodSymbol getEnumeratorMethod,
        MethodSymbol moveNextMethod,
        MethodSymbol currentGetter)
    {
        if (currentGetter.ReturnType.SpecialType == SpecialType.System_Object)
        {
            return ForIterationInfo.ForNonGeneric(
                currentGetter.ReturnType,
                getEnumeratorMethod,
                moveNextMethod,
                currentGetter);
        }

        return new ForIterationInfo(
            ForIterationKind.Generic,
            currentGetter.ReturnType,
            GetEnumeratorMethod: getEnumeratorMethod,
            MoveNextMethod: moveNextMethod,
            CurrentGetter: currentGetter);
    }

    private bool TryResolveEnumeratorMembers(
        TypeSymbol enumeratorType,
        out MethodSymbol moveNextMethod,
        out MethodSymbol currentGetter)
    {
        if (enumeratorType is not NamedTypeSymbol namedEnumerator)
        {
            moveNextMethod = null!;
            currentGetter = null!;
            return false;
        }

        foreach (var method in namedEnumerator.GetMembers("MoveNext").OfType<MethodSymbol>())
        {
            if (method.IsStatic || method.Parameters.Length != 0)
                continue;

            if (method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;

            if (TryResolveEnumeratorCurrentGetter(namedEnumerator, out currentGetter))
            {
                moveNextMethod = method;
                return true;
            }
        }

        foreach (var interfaceType in namedEnumerator.AllInterfaces.OfType<NamedTypeSymbol>())
        {
            foreach (var method in interfaceType.GetMembers("MoveNext").OfType<MethodSymbol>())
            {
                if (method.IsStatic || method.Parameters.Length != 0)
                    continue;

                if (method.ReturnType.SpecialType != SpecialType.System_Boolean)
                    continue;

                // Prefer Current from the original enumerator type (e.g. IEnumerator<T> returns T)
                // over the interface that declared MoveNext (e.g. IEnumerator returns object).
                if (TryResolveEnumeratorCurrentGetter(namedEnumerator, out currentGetter) ||
                    TryResolveEnumeratorCurrentGetter(interfaceType, out currentGetter))
                {
                    moveNextMethod = method;
                    return true;
                }
            }
        }

        moveNextMethod = null!;
        currentGetter = null!;
        return false;
    }

    private static bool TryResolveEnumeratorCurrentGetter(
        NamedTypeSymbol enumeratorType,
        out MethodSymbol currentGetter)
    {
        MethodSymbol? objectGetter = null;

        foreach (var property in enumeratorType.GetMembers("Current").OfType<PropertySymbol>())
        {
            if (property.IsStatic)
                continue;

            if (property.GetMethod is not MethodSymbol getter)
                continue;

            if (getter.IsStatic || getter.Parameters.Length != 0)
                continue;

            if (getter.ReturnType.SpecialType != SpecialType.System_Object)
            {
                currentGetter = getter;
                return true;
            }

            objectGetter ??= getter;
        }

        if (objectGetter is not null)
        {
            currentGetter = objectGetter;
            return true;
        }

        currentGetter = null!;
        return false;
    }

    private bool TryGetGenericEnumerableInterface(NamedTypeSymbol type, out NamedTypeSymbol enumerableInterface)
    {
        if (IsGenericIEnumerableType(type) &&
            type.TypeArguments.Length == 1)
        {
            enumerableInterface = type;
            return true;
        }

        foreach (var interfaceType in type.AllInterfaces.OfType<NamedTypeSymbol>())
        {
            if (IsGenericIEnumerableType(interfaceType) &&
                interfaceType.TypeArguments.Length == 1)
            {
                enumerableInterface = interfaceType;
                return true;
            }
        }

        enumerableInterface = null!;
        return false;
    }

    private bool TryGetGenericAsyncEnumerableInterface(NamedTypeSymbol type, out NamedTypeSymbol enumerableInterface)
    {
        if (IsGenericIAsyncEnumerableType(type) &&
            type.TypeArguments.Length == 1)
        {
            enumerableInterface = type;
            return true;
        }

        foreach (var interfaceType in type.AllInterfaces.OfType<NamedTypeSymbol>())
        {
            if (IsGenericIAsyncEnumerableType(interfaceType) &&
                interfaceType.TypeArguments.Length == 1)
            {
                enumerableInterface = interfaceType;
                return true;
            }
        }

        enumerableInterface = null!;
        return false;
    }

    private static bool ImplementsInterface(NamedTypeSymbol type, NamedTypeSymbol interfaceType)
    {
        if (SymbolEqualityComparer.Default.Equals(type, interfaceType))
            return true;

        foreach (var implementedInterface in type.AllInterfaces)
        {
            if (SymbolEqualityComparer.Default.Equals(implementedInterface, interfaceType))
                return true;
        }

        return false;
    }

    private static bool IsGenericIEnumerableType(NamedTypeSymbol type)
    {
        if (type.SpecialType == SpecialType.System_Collections_Generic_IEnumerable_T)
            return true;

        var definition = type.OriginalDefinition as NamedTypeSymbol
            ?? type.ConstructedFrom as NamedTypeSymbol
            ?? type;

        return definition.MetadataName == "IEnumerable`1" &&
               IsInNamespace(definition.ContainingNamespace, "System.Collections.Generic");
    }

    private static bool IsGenericIAsyncEnumerableType(NamedTypeSymbol type) =>
        IteratorAnalysis.Kind(type) == IteratorMethodKind.AsyncEnumerable;

    private static bool IsInNamespace(NamespaceSymbol? namespaceSymbol, string qualifiedNamespace)
    {
        if (namespaceSymbol is null)
            return false;

        var remaining = qualifiedNamespace;

        while (!namespaceSymbol.IsGlobalNamespace)
        {
            var dot = remaining.LastIndexOf('.');
            var segment = dot >= 0 ? remaining[(dot + 1)..] : remaining;

            if (!string.Equals(namespaceSymbol.Name, segment, StringComparison.Ordinal))
                return false;

            if (dot < 0)
                return namespaceSymbol.ContainingNamespace?.IsGlobalNamespace ?? false;

            remaining = remaining[..dot];
            if (namespaceSymbol.ContainingNamespace is not { } containingNamespace)
                return false;

            namespaceSymbol = containingNamespace;
        }

        return false;
    }

    private BoundStatement ExpressionToStatement(BoundExpression expression)
    {
        return expression switch
        {
            BoundIfExpression ifExpr => new BoundIfStatement(
                ifExpr.Condition,
                ExpressionToStatement(ifExpr.ThenBranch),
                ifExpr.ElseBranch is not null ? ExpressionToStatement(ifExpr.ElseBranch) : null),
            BoundBlockExpression blockExpr => new BoundBlockStatement(blockExpr.Statements, blockExpr.LocalsToDispose),
            BoundAssignmentExpression assignmentExpr => new BoundAssignmentStatement(assignmentExpr),
            _ => new BoundExpressionStatement(expression),
        };
    }

    private BoundStatement BindYieldStatement(YieldStatementSyntax yieldStatement)
    {
        if (yieldStatement.Expression is BreakExpressionSyntax)
        {
            ResolveIteratorInfoForCurrentMethod();
            return new BoundReturnStatement(null);
        }

        if (yieldStatement.Expression is ReturnExpressionSyntax { Expression: { } recoveredExpression })
            return BindYieldValueExpression(recoveredExpression);

        return BindYieldValueExpression(yieldStatement.Expression, yieldStatement.FromKeyword.Kind != SyntaxKind.None);
    }

    private BoundStatement BindYieldValueExpression(ExpressionSyntax expressionSyntax, bool isDelegating = false)
    {
        if (_expressionContextDepth > 0)
        {
            var exprInExpressionContext = BindExpression(expressionSyntax);
            return new BoundExpressionStatement(exprInExpressionContext);
        }

        var expression = BindExpression(expressionSyntax);
        var (kind, elementType) = ResolveIteratorInfoForCurrentMethod();

        if (elementType.TypeKind == TypeKind.Error)
            elementType = Compilation.ErrorTypeSymbol;

        var iteration = isDelegating ? BindYieldFromIteration(expression, expressionSyntax, kind, elementType) : null;
        if (!isDelegating)
            expression = BindYieldValueConversion(expression, elementType, expressionSyntax);

        return new BoundYieldStatement(expression, elementType, kind, iteration);
    }

    public BoundStatement BindStatementInLoop(StatementSyntax syntax)
    {
        using var _ = EnterExecutionScope();
        return BindLoopBody(syntax);
    }

    private NamedTypeSymbol GetGenericEnumeratorDefinition()
        => (NamedTypeSymbol)Compilation.GetSpecialType(
            SpecialType.System_Collections_Generic_IEnumerator_T);

    private NamedTypeSymbol GetNonGenericEnumeratorDefinition()
        => (NamedTypeSymbol)Compilation.GetSpecialType(
            SpecialType.System_Collections_IEnumerator);
}
