using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

// Nested callables own their transfers. Both state machines use the same
// scoped targets, but each chooses how to store and clean up for-loop state.
internal abstract class StateMachineLoopRewriter : BoundTreeRewriter, LoopLoweringServices
{
    private readonly LoopLowering loops;

    private readonly BinaryOperatorServices operators;

    protected StateMachineLoopRewriter(BinaryOperatorServices operators)
    {
        this.operators = operators;
        loops = new LoopLowering(this, this);
    }

    public abstract LabelSymbol CreateLoopLabel(string prefix);
    public abstract bool CanExpand(BoundForStatement node);
    protected abstract LocalSymbol Temporary(string name, TypeSymbol type);
    protected abstract BoundStatement Initialize(LocalSymbol local, BoundExpression value);
    protected abstract BoundExpression Read(LocalSymbol local);
    protected abstract BoundStatement Assign(LocalSymbol local, BoundExpression value);
    protected abstract BoundExpression ConvertValue(BoundExpression value, TypeSymbol type);
    protected abstract BoundStatement Enumeration(BoundForStatement node, LabelSymbol end, LabelSymbol next);

    public BoundStatement ExpandFor(BoundForStatement node, LabelSymbol end, LabelSymbol next) => node.Iteration.Kind switch
    {
        ForIterationKind.Array => ArrayLoop(node, end, next),
        ForIterationKind.Range => RangeLoop(node, end, next),
        _ => Enumeration(node, end, next)
    };

    protected BoundStatement VisitLoopBody(BoundStatement body, LabelSymbol end, LabelSymbol next)
        => loops.VisitBody(body, end, next);

    public BoundStatement VisitRetainedFor(BoundForStatement node) => (BoundStatement)base.VisitForStatement(node)!;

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

    private static BoundStatement Mark(LabelSymbol label)
        => new BoundLabeledStatement(label, new BoundBlockStatement(ImmutableArray<BoundStatement>.Empty));

    private BoundExpression Binary(SyntaxKind kind, BoundExpression left, BoundExpression right)
    {
        if (!BoundBinaryOperator.TryLookup(operators, kind, left.Type!, right.Type!, out var op))
            throw new InvalidOperationException("Missing bound state-machine iteration operator.");
        return new BoundBinaryExpression(left, op, right);
    }

    protected BoundBlockStatement Finish(List<BoundStatement> statements, LocalSymbol? local, BoundStatement body,
        LabelSymbol end, LabelSymbol next, BoundExpression condition, BoundExpression current,
        BoundStatement? advance = null, BoundExpression? overflow = null, ImmutableArray<LocalSymbol> disposables = default)
    {
        var begin = CreateLoopLabel("for_begin");
        statements.Add(Mark(begin));
        statements.Add(new BoundConditionalGotoStatement(end, condition, false));
        var iteration = local is null ? ImmutableArray.Create(body)
            : ImmutableArray.Create(Initialize(local, ConvertValue(current, local.Type)), body);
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

    private BoundStatement ArrayLoop(BoundForStatement node, LabelSymbol end, LabelSymbol next)
    {
        var array = Temporary("array", node.Iteration.ArrayType!);
        var index = Temporary("index", operators.GetSpecialType(SpecialType.System_Int32));
        var statements = new List<BoundStatement>(9)
        {
            Initialize(array, VisitExpression(node.Collection)!),
            Initialize(index, Number(0, index.Type))
        };
        var length = array.Type.GetMembers("Length").OfType<PropertySymbol>().FirstOrDefault()
            ?? array.Type.BaseType!.GetMembers("Length").OfType<PropertySymbol>().First();
        var input = Read(array);
        var offset = Read(index);
        var condition = Binary(SyntaxKind.LessThanToken, offset, new BoundMemberAccessExpression(input, length));
        var current = new BoundArrayAccessExpression(input, [offset], node.Iteration.ElementType);
        var body = VisitLoopBody(node.Body, end, next);
        return Finish(statements, node.Local, body, end, next, condition, current, Assign(index, Binary(SyntaxKind.PlusToken, offset, Number(1, index.Type))));
    }

    private static BoundExpression Number(object value, TypeSymbol type)
        => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, type);

    private BoundStatement RangeLoop(BoundForStatement node, LabelSymbol end, LabelSymbol next)
    {
        var iteration = node.Iteration;
        var type = iteration.ElementType;
        var currentLocal = Temporary("current", type);
        var limitLocal = Temporary("end", type);
        var incrementLocal = Temporary("step", type);
        var current = Read(currentLocal);
        var limit = Read(limitLocal);
        var increment = Read(incrementLocal);
        var statements = new List<BoundStatement>(11)
        {
            Initialize(currentLocal, VisitExpression(iteration.RangeStart!)!),
            Initialize(limitLocal, VisitExpression(iteration.RangeEnd!)!),
            Initialize(incrementLocal, VisitExpression(iteration.RangeStep!)!)
        };
        var wide = type.SpecialType == SpecialType.System_Int64;
        var zero = ConvertValue(Number(0, operators.GetSpecialType(SpecialType.System_Int32)), type);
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
        var body = VisitLoopBody(node.Body, end, next);
        return Finish(statements, node.Local, body, end, next, condition, current, Assign(currentLocal, Binary(SyntaxKind.PlusToken, current, increment)), overflow);
    }
}
