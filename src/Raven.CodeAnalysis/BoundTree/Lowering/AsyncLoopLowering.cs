using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface AsyncLoopLoweringServices
{
    LocalSymbol Temporary(string name, TypeSymbol type);
    LabelSymbol Label(string name);
    BoundExpression Convert(BoundExpression value, TypeSymbol type);
}

// Expose synchronous iteration state before async capture analysis. IL-only loop
// temporaries cannot survive a MoveNext return. Cleanup must respect suspension.
internal sealed class AsyncLoopLowering : BoundTreeRewriter, LoopLoweringServices
{
    private readonly AsyncLoopLoweringServices services;
    private readonly BinaryOperatorServices operators;
    private readonly UseLoweringServices disposal;
    private readonly bool useExceptionHandling;
    private readonly LoopLowering loops;

    internal AsyncLoopLowering(AsyncLoopLoweringServices services, BinaryOperatorServices operators,
        UseLoweringServices disposal, bool useExceptionHandling)
    {
        this.services = services;
        this.operators = operators;
        this.disposal = disposal;
        this.useExceptionHandling = useExceptionHandling;
        loops = new LoopLowering(this, this);
    }

    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;
    public override BoundNode? VisitFunctionStatement(BoundFunctionStatement node) => node;
    public override BoundNode? VisitLabeledStatement(BoundLabeledStatement node)
        => loops.RewriteLabeled(node, false) ?? base.VisitLabeledStatement(node);
    public override BoundNode? VisitForStatement(BoundForStatement node) => loops.RewriteFor(node);
    public override BoundNode? VisitWhileStatement(BoundWhileStatement node) => loops.RewriteWhile(node);
    public override BoundNode? VisitLoopStatement(BoundLoopStatement node) => loops.RewriteLoop(node);
    public override BoundNode? VisitBreakStatement(BoundBreakStatement node)
        => loops.Transfer(node.TargetLabel, false) ?? base.VisitBreakStatement(node);
    public override BoundNode? VisitContinueStatement(BoundContinueStatement node)
        => loops.Transfer(node.TargetLabel, true) ?? base.VisitContinueStatement(node);
    public override BoundNode? VisitBreakExpression(BoundBreakExpression node)
        => loops.TransferExpression(node.TargetLabel, false, node.Type!) ?? base.VisitBreakExpression(node);
    public override BoundNode? VisitContinueExpression(BoundContinueExpression node)
        => loops.TransferExpression(node.TargetLabel, true, node.Type!) ?? base.VisitContinueExpression(node);

    public LabelSymbol CreateLoopLabel(string prefix) => services.Label(prefix);

    public bool CanExpand(BoundForStatement node) => node.Iteration switch
    {
        { Kind: ForIterationKind.Array, ArrayType: not null } => true,
        { Kind: ForIterationKind.Range, RangeStart: not null, RangeEnd: not null, RangeStep: not null } => true,
        {
            Kind: ForIterationKind.Generic or ForIterationKind.NonGeneric, GetEnumeratorMethod: { } get,
            MoveNextMethod: not null, CurrentGetter: not null
        } => get.Parameters.Length == (get.IsExtensionMethod ? 1 : 0),
        _ => false
    };

    public BoundStatement VisitRetainedFor(BoundForStatement node) => (BoundStatement)base.VisitForStatement(node)!;

    public BoundStatement ExpandFor(BoundForStatement node, LabelSymbol end, LabelSymbol next)
    {
        var body = loops.VisitBody(node.Body, end, next);
        return node.Iteration.Kind switch
        {
            ForIterationKind.Array => ArrayLoop(node, body, end, next),
            ForIterationKind.Range => RangeLoop(node, body, end, next),
            _ => Enumeration(node, body, end, next)
        };
    }

    private static BoundStatement Mark(LabelSymbol label)
        => new BoundLabeledStatement(label, new BoundBlockStatement(ImmutableArray<BoundStatement>.Empty));

    private static BoundStatement Declare(LocalSymbol local, BoundExpression value, bool dispose = false)
        => new BoundLocalDeclarationStatement(ImmutableArray.Create(new BoundVariableDeclarator(local, value)), dispose);

    private BoundExpression Binary(SyntaxKind kind, BoundExpression left, BoundExpression right)
    {
        if (!BoundBinaryOperator.TryLookup(operators, kind, left.Type!, right.Type!, out var op))
            throw new InvalidOperationException("Missing bound async iteration operator.");
        return new BoundBinaryExpression(left, op, right);
    }

    private BoundStatement Advance(BoundLocalAccess local, BoundExpression step)
        => new BoundAssignmentStatement(new BoundLocalAssignmentExpression(local.Local, local,
            Binary(SyntaxKind.PlusToken, local, step), disposal.UnitTypeSymbol));

    private BoundBlockStatement Finish(List<BoundStatement> statements, LocalSymbol? local, BoundStatement body,
        LabelSymbol end, LabelSymbol next, BoundExpression condition, BoundExpression current,
        BoundStatement? advance = null, BoundExpression? overflow = null, ImmutableArray<LocalSymbol> disposables = default)
    {
        var begin = services.Label("for_begin");
        statements.Add(Mark(begin));
        statements.Add(new BoundConditionalGotoStatement(end, condition, false));
        var iteration = local is null ? ImmutableArray.Create(body)
            : ImmutableArray.Create(Declare(local, services.Convert(current, local.Type)), body);
        statements.Add(new BoundBlockStatement(iteration));
        statements.Add(Mark(next));
        if (overflow is not null)
            statements.Add(new BoundConditionalGotoStatement(end, overflow, true));
        if (advance is not null)
            statements.Add(advance);
        statements.Add(new BoundGotoStatement(begin, isBackward: true));
        statements.Add(Mark(end));
        return new BoundBlockStatement(statements, disposables);
    }

    private BoundStatement Enumeration(BoundForStatement node, BoundStatement body, LabelSymbol end, LabelSymbol next)
    {
        var iteration = node.Iteration;
        var get = iteration.GetEnumeratorMethod!;
        var iterator = services.Temporary("iterator", get.ReturnType);
        var collection = VisitExpression(node.Collection)!;
        var acquire = get.IsExtensionMethod
            ? new BoundInvocationExpression(get, [collection], extensionReceiver: collection)
            : new BoundInvocationExpression(get, [], receiver: collection);
        var dispose = UseDisposalUtilities.TryResolveUseDisposeMethod(disposal, iterator.Type, false, out var method, out var useAwait);
        var scoped = dispose && !useExceptionHandling;
        var declaration = Declare(iterator, acquire, scoped);
        var receiver = new BoundLocalAccess(iterator);
        var address = iterator.Type.IsValueType;
        var condition = new BoundInvocationExpression(iteration.MoveNextMethod!, [], receiver, requiresReceiverAddress: address);
        var current = new BoundInvocationExpression(iteration.CurrentGetter!, [], receiver, requiresReceiverAddress: address);
        var statements = new List<BoundStatement>(7);
        if (!dispose || !useExceptionHandling || method is null)
        {
            statements.Add(declaration);
            return Finish(statements, node.Local, body, end, next, condition, current,
                disposables: scoped ? ImmutableArray.Create(iterator) : ImmutableArray<LocalSymbol>.Empty);
        }

        var cleanup = new BoundBlockStatement([new BoundExpressionStatement(
            UseDisposalUtilities.CreateDisposeInvocationExpression(disposal, receiver, method, useAwait))]);
        if (iterator.Type.IsReferenceType)
            cleanup = new BoundBlockStatement([new BoundIfStatement(UseDeclarationLowering.HasResource(disposal, receiver), cleanup)]);
        var loop = Finish(statements, node.Local, body, end, next, condition, current);
        return new BoundBlockStatement([declaration, new BoundTryStatement(loop, [], cleanup)]);
    }

    private BoundStatement ArrayLoop(BoundForStatement node, BoundStatement body, LabelSymbol end, LabelSymbol next)
    {
        var array = services.Temporary("array", node.Iteration.ArrayType!);
        var index = services.Temporary("index", operators.GetSpecialType(SpecialType.System_Int32));
        var statements = new List<BoundStatement>(9)
        {
            Declare(array, VisitExpression(node.Collection)!),
            Declare(index, Number(0, index.Type))
        };
        var length = array.Type.GetMembers("Length").OfType<PropertySymbol>().FirstOrDefault()
            ?? array.Type.BaseType!.GetMembers("Length").OfType<PropertySymbol>().First();
        var input = new BoundLocalAccess(array);
        var offset = new BoundLocalAccess(index);
        var condition = Binary(SyntaxKind.LessThanToken, offset, new BoundMemberAccessExpression(input, length));
        var current = new BoundArrayAccessExpression(input, [offset], node.Iteration.ElementType);
        return Finish(statements, node.Local, body, end, next, condition, current, Advance(offset, Number(1, index.Type)));
    }

    private static BoundExpression Number(object value, TypeSymbol type)
        => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, type);

    private BoundStatement RangeLoop(BoundForStatement node, BoundStatement body, LabelSymbol end, LabelSymbol next)
    {
        var iteration = node.Iteration;
        var type = iteration.ElementType;
        var current = new BoundLocalAccess(services.Temporary("current", type));
        var limit = new BoundLocalAccess(services.Temporary("end", type));
        var increment = new BoundLocalAccess(services.Temporary("step", type));
        var statements = new List<BoundStatement>(11)
        {
            Declare(current.Local, VisitExpression(iteration.RangeStart!)!),
            Declare(limit.Local, VisitExpression(iteration.RangeEnd!)!),
            Declare(increment.Local, VisitExpression(iteration.RangeStep!)!)
        };
        var wide = type.SpecialType == SpecialType.System_Int64;
        var zero = services.Convert(Number(0, operators.GetSpecialType(SpecialType.System_Int32)), type);
        var positive = Binary(SyntaxKind.GreaterThanToken, increment, zero);
        var negative = Binary(SyntaxKind.LessThanToken, increment, zero);
        var exclusive = iteration.RangeUpperExclusive;
        var ascending = Binary(exclusive ? SyntaxKind.LessThanToken : SyntaxKind.LessThanOrEqualsToken, current, limit);
        var descending = Binary(exclusive ? SyntaxKind.GreaterThanToken : SyntaxKind.GreaterThanOrEqualsToken, current, limit);
        var condition = Binary(SyntaxKind.BarBarToken,
            Binary(SyntaxKind.AmpersandAmpersandToken, positive, ascending),
            Binary(SyntaxKind.AmpersandAmpersandToken, negative, descending));
        BoundExpression? overflow = null;
        if (wide || type.SpecialType == SpecialType.System_Int32)
        {
            var max = Number(wide ? (object)long.MaxValue : int.MaxValue, type);
            var min = Number(wide ? (object)long.MinValue : int.MinValue, type);
            overflow = new BoundIfExpression(positive,
                Binary(SyntaxKind.GreaterThanToken, current, Binary(SyntaxKind.MinusToken, max, increment)),
                Binary(SyntaxKind.LessThanToken, current, Binary(SyntaxKind.MinusToken, min, increment)));
        }
        return Finish(statements, node.Local, body, end, next, condition, current, Advance(current, increment), overflow);
    }
}
