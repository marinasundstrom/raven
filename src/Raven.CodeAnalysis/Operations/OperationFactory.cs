using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal static class OperationFactory
{
    public static OperationBase? Create(SemanticModel semanticModel, SyntaxNode syntax, BoundNode bound)
    {
        while (syntax is ParenthesizedPatternSyntax groupedPattern)
            syntax = groupedPattern.Pattern;
        bound = OperationClassification.Unwrap(bound, syntax);
        var isImplicit = bound is BoundExpression implicitExpr && implicitExpr.Reason != BoundExpressionReason.None;

        if (syntax is InterpolatedStringExpressionSyntax interpolatedString && bound is BoundExpression boundExpression)
            return new InterpolatedStringOperationImplementation(semanticModel, boundExpression, interpolatedString, isImplicit);

        if (syntax is InterpolatedStringTextSyntax interpolatedText)
            return new InterpolatedStringTextOperationImplementation(semanticModel, interpolatedText, isImplicit);

        if (syntax is InterpolationSyntax interpolation)
            return new InterpolationOperationImplementation(semanticModel, interpolation, isImplicit);

        if (syntax is ArgumentSyntax argumentSyntax && bound is BoundExpression boundArgument)
            return new ArgumentOperationImplementation(semanticModel, boundArgument, argumentSyntax, isImplicit);

        return bound switch
        {
            BoundBlockStatement block => new BlockOperationImplementation(semanticModel, block, OperationKind.Block, syntax, block.LocalsToDispose, null, isImplicit),
            BoundBlockExpression blockExpression => new BlockOperationImplementation(semanticModel, blockExpression, OperationKind.BlockExpression, syntax, blockExpression.LocalsToDispose, blockExpression.Type, isImplicit),
            BoundExpressionStatement statement when syntax is AssignmentStatementSyntax assignmentStatement =>
                new AssignmentOperationImplementation(semanticModel, statement.Expression, assignmentStatement, statement.Expression.Type, isImplicit),
            BoundExpressionStatement statement => new ExpressionStatementOperationImplementation(semanticModel, statement, syntax, isImplicit),
            BoundFunctionStatement function => new FunctionOperationImplementation(semanticModel, function, syntax, isImplicit),
            BoundLocalDeclarationStatement declaration => new VariableDeclarationOperationImplementation(semanticModel, declaration, syntax, isImplicit),
            BoundVariableDeclarator declarator => new VariableDeclaratorOperationImplementation(semanticModel, declarator, syntax, isImplicit),
            BoundReturnStatement returnStatement => new ReturnOperationImplementation(semanticModel, returnStatement, syntax, isImplicit),
            BoundReturnExpression returnExpression => new ReturnExpressionOperationImplementation(semanticModel, returnExpression, syntax, isImplicit),
            BoundBreakExpression breakExpression => new BreakExpressionOperationImplementation(semanticModel, breakExpression, syntax, isImplicit),
            BoundContinueExpression continueExpression => new ContinueExpressionOperationImplementation(semanticModel, continueExpression, syntax, isImplicit),
            BoundYieldExpression yieldExpression => new YieldExpressionOperationImplementation(semanticModel, yieldExpression, syntax, isImplicit),
            BoundYieldStatement yieldStatement => new YieldOperationImplementation(semanticModel, yieldStatement, syntax, isImplicit),
            BoundThrowStatement throwStatement => new ThrowOperationImplementation(semanticModel, throwStatement, syntax, isImplicit),
            BoundThrowExpression throwExpression => new ThrowExpressionOperationImplementation(semanticModel, throwExpression, syntax, isImplicit),
            BoundBreakStatement breakStatement => new BreakOperationImplementation(semanticModel, breakStatement, syntax, isImplicit),
            BoundContinueStatement continueStatement => new ContinueOperationImplementation(semanticModel, continueStatement, syntax, isImplicit),
            BoundGotoStatement gotoStatement => new GotoOperationImplementation(semanticModel, gotoStatement, syntax, isImplicit),
            BoundConditionalGotoStatement conditionalGoto => new ConditionalGotoOperationImplementation(semanticModel, conditionalGoto, syntax, isImplicit),
            BoundLabeledStatement labeled => new LabeledOperationImplementation(semanticModel, labeled, syntax, isImplicit),
            BoundLiteralExpression literal => new LiteralOperationImplementation(semanticModel, literal, syntax, isImplicit),
            BoundDefaultValueExpression defaultValue => new DefaultValueOperationImplementation(semanticModel, defaultValue, syntax, isImplicit),
            BoundLocalAccess local => new LocalReferenceOperationImplementation(semanticModel, local, syntax, isImplicit),
            BoundVariableExpression variable => new VariableReferenceOperationImplementation(semanticModel, variable, syntax, isImplicit),
            BoundParameterAccess parameter => new ParameterReferenceOperationImplementation(semanticModel, parameter, syntax, isImplicit),
            BoundFieldAccess fieldAccess => new FieldReferenceOperationImplementation(semanticModel, fieldAccess, syntax, isImplicit),
            BoundPropertyAccess property => new PropertyReferenceOperationImplementation(semanticModel, property, syntax, isImplicit),
            BoundMethodGroupExpression methodGroup => new MethodReferenceOperationImplementation(semanticModel, methodGroup, syntax, isImplicit),
            BoundUnaryExpression unary => new UnaryOperationImplementation(semanticModel, unary, syntax, isImplicit),
            BoundBinaryExpression binary => new BinaryOperationImplementation(semanticModel, binary, syntax, isImplicit),
            BoundNullCoalesceExpression coalesce => new CoalesceOperationImplementation(semanticModel, coalesce, syntax, isImplicit),
            BoundNameOfExpression nameOf => new NameOfOperationImplementation(semanticModel, nameOf, syntax, isImplicit),
            BoundParenthesizedExpression parenthesized => new ParenthesizedOperationImplementation(semanticModel, parenthesized, syntax, isImplicit),
            BoundConversionExpression cast => new ConversionOperationImplementation(semanticModel, cast, cast.Conversion, syntax, isImplicit),
            BoundAsExpression asExpression => new ConversionOperationImplementation(semanticModel, asExpression, asExpression.Conversion, syntax, isImplicit),
            BoundPropagateExpression propagateExpression => new PropagationOperationImplementation(semanticModel, propagateExpression, syntax, isImplicit),
            BoundDereferenceExpression dereferenceExpression => new DereferenceOperationImplementation(semanticModel, dereferenceExpression, syntax, isImplicit),
            BoundConditionalReceiverExpression receiver => new ConditionalAccessInstanceOperationImplementation(semanticModel, receiver, syntax),
            BoundConditionalAccessExpression conditionalAccess => new ConditionalAccessOperationImplementation(semanticModel, conditionalAccess, syntax, isImplicit),
            BoundCarrierConditionalAccessExpression carrierConditionalAccess => new ConditionalAccessOperationImplementation(semanticModel, carrierConditionalAccess, syntax, isImplicit),
            BoundIfStatement conditionalStatement => new ConditionalOperationImplementation(semanticModel, conditionalStatement, syntax, null, isImplicit),
            BoundIfExpression conditionalExpression => new ConditionalOperationImplementation(semanticModel, conditionalExpression, syntax, conditionalExpression.Type, isImplicit),
            BoundTryExpression tryExpression => new TryExpressionOperationImplementation(semanticModel, tryExpression, syntax, isImplicit),
            BoundAwaitExpression awaitExpression => new AwaitOperationImplementation(semanticModel, awaitExpression, syntax, isImplicit),
            BoundWhileStatement whileStatement => new WhileLoopOperationImplementation(semanticModel, whileStatement, syntax, isImplicit),
            BoundLoopStatement loopStatement => new LoopStatementOperationImplementation(semanticModel, loopStatement, syntax, isImplicit),
            BoundLockStatement lockStatement => new LockOperationImplementation(semanticModel, lockStatement, syntax, isImplicit),
            BoundForStatement forStatement => new ForLoopOperationImplementation(semanticModel, forStatement, syntax, isImplicit),
            BoundInvocationExpression invocation => new InvocationOperationImplementation(semanticModel, invocation, syntax, isImplicit),
            BoundObjectCreationExpression creation => new ObjectCreationOperationImplementation(semanticModel, creation, syntax, isImplicit),
            BoundObjectInitializer initializer => new ObjectInitializerOperationImplementation(semanticModel, initializer, syntax, isImplicit),
            BoundObjectInitializerAssignmentEntry assignmentEntry => new ObjectInitializerAssignmentOperationImplementation(semanticModel, assignmentEntry, syntax, isImplicit),
            BoundObjectInitializerExpressionEntry expressionEntry => new ObjectInitializerExpressionEntryOperationImplementation(semanticModel, expressionEntry, syntax, isImplicit),
            BoundWithExpression withExpression => new WithOperationImplementation(semanticModel, withExpression, syntax, isImplicit),
            BoundAssignmentExpression assignmentExpression => new AssignmentOperationImplementation(semanticModel, assignmentExpression, syntax, assignmentExpression.Type, isImplicit),
            BoundAssignmentStatement assignmentStatement => new AssignmentOperationImplementation(semanticModel, assignmentStatement.Expression, syntax, assignmentStatement.Expression.Type, isImplicit),
            BoundDelegateCreationExpression delegateCreation => new DelegateCreationOperationImplementation(semanticModel, delegateCreation, syntax, isImplicit),
            BoundTupleExpression tuple => new TupleOperationImplementation(semanticModel, tuple, syntax, isImplicit),
            BoundFunctionExpression lambda => new LambdaOperationImplementation(semanticModel, lambda, syntax, isImplicit),
            BoundUnionCaseExpression unionCase => new UnionCaseOperationImplementation(semanticModel, unionCase, syntax, isImplicit),
            BoundAddressOfExpression addressOf => new AddressOfOperationImplementation(semanticModel, addressOf, syntax, isImplicit),
            BoundStackAllocExpression stackAlloc when syntax is StackAllocExpressionSyntax allocation =>
                new StackAllocOperationImplementation(semanticModel, stackAlloc, allocation, isImplicit),
            BoundStackAllocExpression stackAlloc =>
                new SimpleOperationImplementation(semanticModel, OperationKind.StackAlloc, syntax, stackAlloc.Type, isImplicit),
            BoundArrayAccessExpression arrayAccess => new ElementAccessOperationImplementation(semanticModel, arrayAccess, OperationKind.ArrayElement, syntax, isImplicit),
            BoundIndexerAccessExpression indexerAccess => new ElementAccessOperationImplementation(semanticModel, indexerAccess, OperationKind.IndexerElement, syntax, isImplicit),
            BoundIndexExpression indexExpression => new IndexOperationImplementation(semanticModel, indexExpression, syntax, isImplicit),
            BoundRangeExpression rangeExpression => new RangeOperationImplementation(semanticModel, rangeExpression, syntax, isImplicit),
            BoundTypeOfExpression typeOf => new TypeOfOperationImplementation(semanticModel, typeOf, syntax, isImplicit),
            BoundMatchExpression matchExpression => new MatchOperationImplementation(semanticModel, matchExpression, syntax, isImplicit),
            BoundMatchStatement matchStatement => new MatchOperationImplementation(semanticModel, matchStatement, syntax, isImplicit),
            BoundIsPatternExpression isPattern => new IsPatternOperationImplementation(semanticModel, isPattern, syntax, isImplicit),
            BoundCasePattern casePattern => new CasePatternOperationImplementation(semanticModel, casePattern, syntax, isImplicit),
            BoundDeclarationPattern declarationPattern => new DeclarationPatternOperationImplementation(semanticModel, declarationPattern, syntax, isImplicit),
            BoundConstantPattern constantPattern => new ConstantPatternOperationImplementation(semanticModel, constantPattern, syntax, isImplicit),
            BoundComparisonPattern relationalPattern => new ComparisonPatternOperationImplementation(semanticModel, relationalPattern, syntax, isImplicit),
            BoundPositionalPattern tuplePattern => new PositionalPatternOperationImplementation(semanticModel, tuplePattern, syntax, isImplicit),
            BoundDeconstructPattern deconstructPattern => new RecursivePatternOperationImplementation(semanticModel, deconstructPattern, syntax, isImplicit),
            BoundRangePattern rangePattern => new RangePatternOperationImplementation(semanticModel, rangePattern, syntax, isImplicit),
            BoundPropertyPattern propertyPattern => new PropertyPatternOperationImplementation(semanticModel, propertyPattern, syntax, isImplicit),
            BoundDictionaryPattern dictionaryPattern => new DictionaryPatternOperationImplementation(semanticModel, dictionaryPattern, syntax, isImplicit),
            BoundDiscardPattern discardPattern => new DiscardPatternOperationImplementation(semanticModel, discardPattern, syntax, isImplicit),
            BoundNotPattern notPattern => new NotPatternOperationImplementation(semanticModel, notPattern, syntax, isImplicit),
            BoundAndPattern andPattern => new AndPatternOperationImplementation(semanticModel, andPattern, syntax, isImplicit),
            BoundOrPattern orPattern => new OrPatternOperationImplementation(semanticModel, orPattern, syntax, isImplicit),
            BoundSingleVariableDesignator singleVariableDesignator => new SingleVariableDesignatorOperationImplementation(semanticModel, singleVariableDesignator, syntax, isImplicit),
            BoundDiscardDesignator discardDesignator => new DiscardDesignatorOperationImplementation(semanticModel, discardDesignator, syntax, isImplicit),
            BoundArrayCreationExpression array when syntax is InvocationExpressionSyntax invocation => new ArrayCreationOperationImplementation(semanticModel, array, invocation, isImplicit),
            BoundCollectionExpression collection => new CollectionOperationImplementation(semanticModel, collection, syntax, isImplicit),
            BoundDictionaryExpression dictionary => new DictionaryOperationImplementation(semanticModel, dictionary, syntax, isImplicit),
            BoundCollectionComprehensionExpression comprehension => new CollectionComprehensionOperationImplementation(semanticModel, comprehension, syntax, isImplicit),
            BoundEmptyCollectionExpression emptyCollection => new EmptyCollectionOperationImplementation(semanticModel, emptyCollection, syntax, isImplicit),
            BoundSpreadElement spreadElement => new SpreadElementOperationImplementation(semanticModel, spreadElement, syntax, isImplicit),
            BoundTypeExpression typeExpression => new TypeOperationImplementation(semanticModel, typeExpression, syntax, isImplicit),
            BoundNamespaceExpression namespaceExpression => new NamespaceOperationImplementation(semanticModel, namespaceExpression, syntax, isImplicit),
            BoundSelfExpression selfExpression => new SelfOperationImplementation(semanticModel, selfExpression, syntax, isImplicit),
            BoundTryStatement tryStatement => new TryOperationImplementation(semanticModel, tryStatement, syntax, isImplicit),
            BoundCatchClause catchClause => new CatchClauseOperationImplementation(semanticModel, catchClause, syntax, isImplicit),
            BoundUnitExpression unitExpression => new UnitOperationImplementation(semanticModel, unitExpression, syntax, isImplicit),
            BoundMemberAccessExpression member => MemberReference(member.Member, member.Receiver, member.Type),
            BoundPointerMemberAccessExpression pointer => MemberReference(pointer.Member, pointer.PointerReceiver, pointer.Type),
            BoundErrorExpression error => new InvalidOperationImplementation(semanticModel, error, syntax, isImplicit),
            BoundArrayCreationExpression array => new SimpleOperationImplementation(semanticModel, OperationKind.ArrayCreation, syntax, array.Type, isImplicit),
            _ => new SimpleOperationImplementation(semanticModel, OperationKind.None, syntax, (bound as BoundExpression)?.Type, isImplicit)
        };

        OperationBase MemberReference(Symbol member, BoundExpression? receiver, TypeSymbol? type)
        {
            var kind = OperationClassification.Member(member);
            return kind == OperationKind.None
                ? new SimpleOperationImplementation(semanticModel, kind, syntax, type, isImplicit)
                : new MemberReferenceOperationImplementation(semanticModel, kind, syntax, member, type, receiver, isImplicit);
        }
    }
}
