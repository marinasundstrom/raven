using System;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    public override BoundExpression BindExpression(ExpressionSyntax syntax)
    {
        SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
        using var scope = EnterExecutionScope();

        if (syntax is FreestandingMacroExpressionSyntax invocationMacro)
            OnFreestandingMacroExpressionBinding(invocationMacro);

        var target = GetScopedTargetType(syntax);
        // Collections and lambdas may acquire a target after the initial inference pass.
        var cacheable = target is not null || syntax is not (CollectionExpressionSyntax or ArrayExpressionSyntax or FunctionExpressionSyntax);
        if (cacheable && TryGetCachedBoundNode(syntax, target) is BoundExpression cached)
            return cached;

        var boundNode = syntax switch
        {
            LiteralExpressionSyntax literal => LiteralBinding.Bind(this, literal),
            IdentifierNameSyntax identifier => BindIdentifierName(identifier),
            TypeSyntax type => BindTypeSyntaxAsExpression(type),
            InfixOperatorExpressionSyntax binary => BinaryExpressionBinding.Bind(this, binary),
            NullCoalesceExpressionSyntax coalesce => BindNullCoalesceExpression(coalesce),
            RangeExpressionSyntax rangeExpression => RangeExpressionBinding.Range(this, rangeExpression),
            InvocationExpressionSyntax invocation => BindInvocationExpression(invocation),
            WithExpressionSyntax withExpression => BindWithExpression(withExpression),
            MemberAccessExpressionSyntax memberAccess => BindMemberAccessExpression(memberAccess),
            MemberBindingExpressionSyntax memberBinding => BindMemberBindingExpression(memberBinding),
            ConditionalAccessExpressionSyntax conditionalAccess => BindConditionalAccessExpression(conditionalAccess),
            ElementAccessExpressionSyntax elementAccess => BindElementAccessExpression(elementAccess),
            AssignmentExpressionSyntax assignment => BindAssignmentExpression(assignment),
            CollectionExpressionSyntax collection => BindCollectionExpression(collection),
            ArrayExpressionSyntax arrayExpression => BindArrayExpression(arrayExpression),
            ObjectInitializerExpressionSyntax objectInitializer => BindObjectInitializerExpressionForSemanticQuery(objectInitializer),
            CheckedExpressionSyntax checkedExpression => CheckedBinding.Bind(this, checkedExpression),
            ParenthesizedExpressionSyntax parenthesizedExpression => ConversionExpressionBinding.Parenthesized(this, parenthesizedExpression),
            CastExpressionSyntax castExpression => ConversionExpressionBinding.Cast(this, Compilation, _diagnostics, castExpression),
            AsExpressionSyntax asExpression => ConversionExpressionBinding.As(this, Compilation, asExpression),
            DefaultExpressionSyntax defaultExpression => LiteralBinding.BindDefault(this, defaultExpression),
            TypeOfExpressionSyntax typeOfExpression => TypeQueryBinding.TypeOf(this, typeOfExpression),
            SizeOfExpressionSyntax sizeOfExpression => TypeQueryBinding.SizeOf(this, sizeOfExpression),
            StackAllocExpressionSyntax stackAllocExpression => AllocationBinding.BindStack(this, _diagnostics, stackAllocExpression),
            NameOfExpressionSyntax nameOfExpression => TypeQueryBinding.NameOf(this, nameOfExpression),
            TupleExpressionSyntax tupleExpression => TupleExpressionBinding.Bind(this, Compilation, tupleExpression, GetTargetType(tupleExpression)),
            IfExpressionSyntax ifExpression => IfExpressionBinding.Bind(this, _diagnostics, ifExpression),
            IfPatternExpressionSyntax ifPatternExpression => IfExpressionBinding.Bind(this, _diagnostics, ifPatternExpression),
            BlockSyntax block => BindBlock(block, allowReturn: _allowReturnsInExpression || _allowReturnsInBlockExpressionsOnly),
            UnsafeExpressionSyntax unsafeExpression => BindUnsafeExpression(unsafeExpression, _allowReturnsInExpression || _allowReturnsInBlockExpressionsOnly),
            IsPatternExpressionSyntax isPatternExpression => BindIsPatternExpression(isPatternExpression),
            MatchExpressionSyntax matchExpression => BindMatchExpression(
                matchExpression,
                matchExpression.Expression,
                matchExpression.Arms, _allowReturnsInExpression),
            PostfixMatchExpressionSyntax matchExpression => BindMatchExpression(
                matchExpression,
                matchExpression.Expression,
                matchExpression.Arms, _allowReturnsInExpression),
            TryExpressionSyntax tryExpression => TryExpressionBinding.Bind(this, tryExpression),
            ReturnExpressionSyntax returnExpression => BindReturnExpression(returnExpression),
            ThrowExpressionSyntax throwExpression => BindThrowExpression(throwExpression),
            BreakExpressionSyntax breakExpression => BindBreakExpression(breakExpression),
            ContinueExpressionSyntax continueExpression => BindContinueExpression(continueExpression),
            YieldExpressionSyntax yieldExpression => BindYieldExpression(yieldExpression),
            PropagateExpressionSyntax propagateExpression => BindPropagateExpression(propagateExpression),
            FunctionExpressionSyntax lambdaExpression => BindLambdaExpression(lambdaExpression),
            InterpolatedStringExpressionSyntax interpolated => StringInterpolationBinding.Bind(this, interpolated),
            PrefixOperatorExpressionSyntax unaryExpression => UnaryExpressionBinding.Prefix(this, _diagnostics, unaryExpression),
            PostfixOperatorExpressionSyntax postfixUnary => UnaryExpressionBinding.Postfix(this, _diagnostics, postfixUnary),
            IndexExpressionSyntax indexExpression => RangeExpressionBinding.Index(this, indexExpression),
            SelfExpressionSyntax selfExpression => BindSelfExpression(selfExpression),
            BaseExpressionSyntax baseExpression => BindBaseExpression(baseExpression),
            ReceiverBindingExpressionSyntax receiverBindingExpression => BindReceiverBindingExpression(receiverBindingExpression),
            DiscardExpressionSyntax discardExpression => BindDiscardExpression(discardExpression),
            FreestandingMacroExpressionSyntax macro => FreestandingMacroBinding.Expression(this, macro, target),
            UnitExpressionSyntax => BoundFactory.UnitExpression(),
            ExpressionSyntax.Missing => ErrorExpression(reason: BoundExpressionReason.NotFound),
            _ => throw new NotSupportedException($"Unsupported expression: {syntax.Kind}")
        };

        if (boundNode is BoundUnionCaseExpression { CaseConstructor: null } value)
            boundNode = UnionCaseValueBinding.Complete(this, value, syntax);

        boundNode = CheckedBinding.Validate(this, _diagnostics, boundNode, syntax);
        if (cacheable)
            CacheBoundNode(syntax, boundNode, target);

        return boundNode;
    }

    private BoundExpression BindObjectInitializerExpressionForSemanticQuery(ObjectInitializerExpressionSyntax syntax)
    {
        if (syntax.Parent is InvocationExpressionSyntax invocation)
        {
            var boundInvocation = BindExpression(invocation);
            if (boundInvocation.Type is { TypeKind: not TypeKind.Error } type)
                return new BoundDefaultValueExpression(type);
        }

        return new BoundErrorExpression(Compilation.ErrorTypeSymbol, null, BoundExpressionReason.OtherError);
    }

    private BoundExpression BindReceiverBindingExpression(ReceiverBindingExpressionSyntax syntax)
    {
        _diagnostics.ReportInvalidInvocation(syntax.GetLocation());
        return ErrorExpression(reason: BoundExpressionReason.NotFound);
    }

    private BoundExpression BindDiscardExpression(DiscardExpressionSyntax discardExpression)
    {
        _diagnostics.ReportDiscardExpressionNotAllowed(discardExpression.GetLocation());
        return ErrorExpression(reason: BoundExpressionReason.UnsupportedOperation);
    }
}
