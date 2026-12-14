using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal abstract class IteratorMoveNextRewriter : IteratorLoopLowering
{
    private readonly TypeInferenceServices _conversions;
    private readonly SynthesizedIteratorTypeSymbol _stateMachine;
    private readonly TypeSymbol _boolType;
    private readonly TypeSymbol _unitType;
    private readonly IteratorMoveNextBody _body;
    private List<IteratorPendingCleanup>? _pendingCleanup;

    protected IteratorMoveNextRewriter(BinaryOperatorServices operators, UseLoweringServices disposal,
        TypeInferenceServices conversions, SynthesizedIteratorTypeSymbol machine, MethodSymbol owner)
        : base(operators, disposal, conversions, machine, owner)
    {
        _conversions = conversions;
        _stateMachine = machine;
        _boolType = operators.GetSpecialType(SpecialType.System_Boolean);
        _unitType = disposal.UnitTypeSymbol;
        _body = new IteratorMoveNextBody(Dispatch, owner, machine, machine.StateField, machine.CurrentField, _boolType, _unitType);
    }

    internal BoundBlockStatement? DisposeBody { get; private set; }

    protected abstract BoundExpression LowerMatchExpression(BoundMatchExpression expression);
    protected abstract BoundStatement LowerMatchStatement(BoundMatchStatement statement);

    internal BoundBlockStatement Rewrite(BoundBlockStatement block)
    {
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        Storage.VisitBlockStatement(block);
        var rewrittenBody = (BoundBlockStatement)VisitBlockStatement(block);

        if (_pendingCleanup is not null)
            DisposeBody = IteratorDisposalLowering.Build(_pendingCleanup, _stateMachine, _stateMachine.StateField, _unitType);

        return _body.Build(rewrittenBody);
    }

    public override BoundNode? VisitLocalDeclarationStatement(BoundLocalDeclarationStatement node)
    {
        if (node is null)
            return null;

        var hoistedStatements = new List<BoundStatement>();
        List<BoundVariableDeclarator>? remainingDeclarators = null;

        foreach (var declarator in node.Declarators)
        {
            var initializer = VisitExpression(declarator.Initializer) ?? declarator.Initializer;
            if (initializer?.Type?.SpecialType == SpecialType.System_Unit &&
                BoundNodeFacts.ContainsControlTransfer(initializer))
            {
                // Complete suspension before loading the assignment receiver. Keep
                // the expression's scope and cleanup intact while discarding its unit value.
                hoistedStatements.Add(new BoundExpressionStatement(initializer));
                initializer = new BoundUnitExpression(_unitType);
            }

            if (_stateMachine.TryGetHoistedLocalField(declarator.Local, out var field))
            {
                if (initializer is not null)
                {
                    var assignment = new BoundFieldAssignmentExpression(
                        new BoundSelfExpression(_stateMachine),
                        field,
                        initializer,
                        _unitType);
                    hoistedStatements.Add(new BoundAssignmentStatement(assignment));
                }
            }
            else
            {
                remainingDeclarators ??= [];
                if (!ReferenceEquals(initializer, declarator.Initializer))
                    remainingDeclarators.Add(new BoundVariableDeclarator(declarator.Local, initializer, declarator.FixedAddressInitializer, declarator.FixedPinnedLocal));
                else
                    remainingDeclarators.Add(declarator);
            }
        }

        if (remainingDeclarators is null)
        {
            return hoistedStatements.Count switch
            {
                0 => new BoundBlockStatement(Array.Empty<BoundStatement>()),
                1 => hoistedStatements[0],
                _ => new BoundBlockStatement(hoistedStatements),
            };
        }

        var declaration = new BoundLocalDeclarationStatement(remainingDeclarators, node.IsUsing);
        if (hoistedStatements.Count == 0)
            return declaration;

        hoistedStatements.Add(declaration);
        return new BoundBlockStatement(hoistedStatements);
    }

    public override BoundNode? VisitLocalAccess(BoundLocalAccess node)
    {
        if (node is null)
            return null;

        if (_stateMachine.TryGetHoistedLocalField(node.Local, out var field))
            return new BoundFieldAccess(field, node.Reason);

        return node;
    }

    public override BoundNode? VisitAddressOfExpression(BoundAddressOfExpression node)
    {
        SourceFieldSymbol? field = null;
        if (node.Symbol is LocalSymbol local)
            _stateMachine.TryGetHoistedLocalField(local, out field);
        else if (node.Symbol is ParameterSymbol parameter &&
            _stateMachine.ParameterFieldMap.TryGetValue(parameter, out var parameterField))
            field = parameterField;

        if (field is not null)
        {
            var receiver = new BoundSelfExpression(_stateMachine);
            return new BoundAddressOfExpression(field, field.Type, receiver,
                new BoundMemberAccessExpression(receiver, field), node.IsOutDiscard, node.IsUntypedOutDeclaration);
        }

        return base.VisitAddressOfExpression(node);
    }

    public override BoundNode? VisitVariableExpression(BoundVariableExpression node)
    {
        if (node is null)
            return null;

        if (_stateMachine.TryGetHoistedLocalField(node.Variable, out var field))
            return new BoundFieldAccess(field, node.Reason);

        return node;
    }

    public override BoundExpression? VisitSelfExpression(BoundSelfExpression node)
    {
        if (!SymbolEqualityComparer.Default.Equals(node.Type, _stateMachine) &&
            _stateMachine.ThisField is { } thisField)
            return new BoundMemberAccessExpression(new BoundSelfExpression(_stateMachine), thisField);

        return node;
    }

    public override BoundExpression? VisitBaseExpression(BoundBaseExpression node)
    {
        if (node.Receiver is not null)
            return (BoundExpression?)base.VisitBaseExpression(node);
        if (_stateMachine.ThisField is { } thisField)
            return new BoundBaseExpression(node.Type, node.Reason,
                new BoundMemberAccessExpression(new BoundSelfExpression(_stateMachine), thisField));
        return node;
    }

    private BoundExpression? RewriteInstanceReceiver(BoundExpression? receiver, FieldSymbol field)
    {
        if (receiver is not null)
            return VisitExpression(receiver) ?? receiver;
        if (!field.IsStatic &&
            !SymbolEqualityComparer.Default.Equals(field.ContainingType, _stateMachine) &&
            _stateMachine.ThisField is { } thisField)
            return new BoundMemberAccessExpression(new BoundSelfExpression(_stateMachine), thisField);
        return null;
    }

    public override BoundNode? VisitFieldAccess(BoundFieldAccess node)
    {
        var receiver = RewriteInstanceReceiver(node.Receiver, node.Field);
        return node.Update(receiver, node.Field, node.Reason);
    }

    public override BoundNode? VisitFieldAssignmentExpression(BoundFieldAssignmentExpression node)
    {
        var receiver = RewriteInstanceReceiver(node.Receiver, node.Field);
        var right = VisitExpression(node.Right) ?? node.Right;
        return node.Update(receiver, node.Field, right, node.UnitType, node.RequiresReceiverAddress);
    }

    public override BoundNode? VisitParameterAccess(BoundParameterAccess node)
    {
        if (node is null)
            return null;

        if (_stateMachine.ParameterFieldMap.TryGetValue(node.Parameter, out var field))
            return new BoundFieldAccess(field, node.Reason);

        return node;
    }

    public override BoundNode? VisitReturnStatement(BoundReturnStatement node)
    {
        if (node is null)
            return null;

        var expression = node.Expression is null
            ? null
            : VisitExpression(node.Expression) ?? node.Expression;

        return _body.Return(expression is null ? null : ConvertValue(expression, _boolType));
    }

    public override BoundNode? VisitLocalAssignmentExpression(BoundLocalAssignmentExpression node)
    {
        if (node is null)
            return null;

        var right = VisitExpression(node.Right) ?? node.Right;

        if (_stateMachine.TryGetHoistedLocalField(node.Local, out var field))
            return new BoundFieldAssignmentExpression(
                new BoundSelfExpression(_stateMachine),
                field,
                right,
                _unitType);

        if (!ReferenceEquals(right, node.Right))
        {
            return new BoundLocalAssignmentExpression(node.Local, node.LocalAccess, right, _unitType);
        }

        return node;
    }

    public override BoundNode? VisitBlockStatement(BoundBlockStatement node)
    {
        if (node is null)
            return null;

        var statements = new List<BoundStatement>();
        foreach (var statement in node.Statements)
        {
            var rewritten = VisitStatement(statement);
            if (rewritten is BoundBlockStatement rewrittenBlock &&
                !rewrittenBlock.Statements.Any() &&
                rewrittenBlock.LocalsToDispose.Length == 0)
            {
                continue;
            }

            statements.Add(rewritten);
        }

        return new BoundBlockStatement(statements, node.LocalsToDispose, node.IntroduceILScope);
    }

    public override BoundNode? VisitTryStatement(BoundTryStatement node)
    {
        if (node is null)
            return null;

        var firstState = Dispatch.Count;
        IteratorFinallyFrame? frame = null;
        if (node.FinallyBlock is not null)
        {
            frame = new IteratorFinallyFrame(CurrentFinally);
            CurrentFinally = frame;
        }

        try
        {
            var tryBlock = (BoundBlockStatement)VisitBlockStatement(node.TryBlock);

            var catches = node.CatchClauses;
            if (!catches.IsEmpty)
            {
                var catchBuilder = ImmutableArray.CreateBuilder<BoundCatchClause>(catches.Length);
                foreach (var catchClause in catches)
                    catchBuilder.Add((BoundCatchClause)VisitCatchClause(catchClause)!);

                catches = catchBuilder.MoveToImmutable();
            }

            BoundBlockStatement? finallyBlock = null;
            if (node.FinallyBlock is not null)
            {
                var rewrittenFinally = (BoundBlockStatement)VisitBlockStatement(node.FinallyBlock);
                finallyBlock = Dispatch.GuardFinally(rewrittenFinally);

                if (frame is not null)
                    frame.FinallyBlock = finallyBlock;
            }

            return Dispatch.Protect(new BoundTryStatement(tryBlock, catches, finallyBlock, node.Kind), firstState);
        }
        finally
        {
            if (frame is not null)
                CurrentFinally = frame.Parent;
        }
    }

    public override BoundNode? VisitYieldStatement(BoundYieldStatement node)
    {
        if (node is null)
            return null;

        var resumeState = Dispatch.Allocate();
        var expression = VisitExpression(node.Expression) ?? node.Expression;
        var currentValue = ApplyElementConversion(expression);

        if (CurrentFinally is { } frame)
        {
            _pendingCleanup ??= [];
            _pendingCleanup.Add(new IteratorPendingCleanup(Dispatch.IsState(resumeState.Value), frame));
        }

        return _body.Suspend(resumeState, currentValue);
    }

    public override BoundNode? VisitYieldExpression(BoundYieldExpression node)
    {
        var rewritten = (BoundStatement)VisitYieldStatement(
            new BoundYieldStatement(node.Expression, node.ElementType, node.IteratorKind))!;
        return new BoundBlockExpression(
            [rewritten, new BoundExpressionStatement(new BoundUnitExpression(_unitType))],
            _unitType,
            []);
    }

    public override BoundNode? VisitReturnExpression(BoundReturnExpression node)
    {
        var rewritten = (BoundBlockStatement)VisitReturnStatement(
            new BoundReturnStatement(node.Expression))!;
        return new BoundBlockExpression(rewritten.Statements, node.Type, rewritten.LocalsToDispose);
    }

    public override BoundNode? VisitMatchExpression(BoundMatchExpression node)
    {
        var expression = VisitExpression(node.Expression) ?? node.Expression;
        var arms = RewriteMatchArms(node.Arms);
        var rewritten = node.Update(expression, arms, node.Type);
        return LowerMatchExpression(rewritten);
    }

    public override BoundNode? VisitMatchStatement(BoundMatchStatement node)
    {
        var expression = VisitExpression(node.Expression) ?? node.Expression;
        var arms = RewriteMatchArms(node.Arms);
        var rewritten = node.Update(expression, arms);
        return LowerMatchStatement(rewritten);
    }

    private ImmutableArray<BoundMatchArm> RewriteMatchArms(ImmutableArray<BoundMatchArm> arms)
    {
        var rewritten = ImmutableArray.CreateBuilder<BoundMatchArm>(arms.Length);
        foreach (var arm in arms)
        {
            var guard = arm.Guard is null ? null : VisitExpression(arm.Guard) ?? arm.Guard;
            var expression = VisitExpression(arm.Expression) ?? arm.Expression;
            rewritten.Add(new BoundMatchArm(arm.Pattern, guard, expression));
        }

        return rewritten.MoveToImmutable();
    }

    private BoundExpression ApplyElementConversion(BoundExpression expression)
    {
        var targetType = _stateMachine.ElementType ?? _stateMachine.Services.ErrorTypeSymbol;
        var sourceType = expression.Type ?? _stateMachine.Services.ErrorTypeSymbol;

        if (SymbolEqualityComparer.Default.Equals(sourceType, targetType))
            return expression;

        var conversion = _conversions.ClassifyConversion(sourceType, targetType, true);
        if (!conversion.Exists || conversion.IsIdentity)
            return expression;

        return new BoundConversionExpression(expression, targetType, conversion);
    }
}
