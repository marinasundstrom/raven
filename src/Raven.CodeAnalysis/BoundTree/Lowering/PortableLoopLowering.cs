using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface PortableLoopLoweringServices
{
    LocalSymbol Temporary(string name, TypeSymbol type, bool mutable);
    LabelSymbol Label(string name);
    BoundExpression Input(BoundExpression expression);
    BoundStatement Body(BoundStatement body, LabelSymbol end, LabelSymbol next);
    BoundExpression ConvertReceiver(BoundExpression receiver, TypeSymbol type);
}

internal readonly struct PortableLoopLowering(PortableLoopLoweringServices services, BinaryOperatorServices operators)
{
    internal static bool SupportsArray(BoundForStatement node) =>
        node.Iteration is { Kind: ForIterationKind.Array, ArrayType: { IsSZArray: true } array } &&
        node.Local is { } local && SymbolEqualityComparer.Default.Equals(local.Type, array.ElementType);

    internal static bool SupportsRange(BoundForStatement node) =>
        node.Iteration is { Kind: ForIterationKind.Range, RangeStart: not null, RangeEnd: not null, RangeStep: not null } iteration &&
        iteration.ElementType.SpecialType is SpecialType.System_Int32 or SpecialType.System_Int64 &&
        (node.Local is null || SymbolEqualityComparer.Default.Equals(node.Local.Type, iteration.ElementType));

    internal static bool SupportsEnumeration(BoundForStatement node) =>
        node.Iteration is { Kind: ForIterationKind.Generic, GetEnumeratorMethod: { } get, MoveNextMethod: { } next, CurrentGetter: { } current } &&
        node.Local is { } local && get.ReturnType.IsReferenceType &&
        SymbolEqualityComparer.Default.Equals(local.Type, current.ReturnType) && next.ReturnType.SpecialType == SpecialType.System_Boolean &&
        !next.IsStatic && !current.IsStatic && next.Parameters.IsEmpty && current.Parameters.IsEmpty &&
        (get.IsStatic ? get.IsExtensionMethod && get.Parameters.Length == 1 : get.Parameters.IsEmpty);

    private static BoundStatement Declare(LocalSymbol local, BoundExpression value, bool dispose = false)
        => new BoundLocalDeclarationStatement(ImmutableArray.Create(new BoundVariableDeclarator(local, value)), dispose);

    private static BoundStatement Mark(LabelSymbol label)
        => new BoundLabeledStatement(label, new BoundBlockStatement(ImmutableArray<BoundStatement>.Empty));

    private static BoundExpression Read(LocalSymbol local) => new BoundLocalAccess(local);

    private static BoundExpression Number(object value, TypeSymbol type)
        => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, type);

    private BoundExpression Binary(BoundExpression left, SyntaxKind kind, BoundExpression right)
    {
        if (!BoundBinaryOperator.TryLookup(operators, kind, left.Type!, right.Type!, out var op))
            throw new InvalidOperationException("Missing built-in portable loop operator");
        return new BoundBinaryExpression(left, op, right);
    }

    private BoundStatement Advance(LocalSymbol local, BoundExpression step)
        => new BoundAssignmentStatement(new BoundLocalAssignmentExpression(local, Read(local),
            Binary(Read(local), SyntaxKind.PlusToken, step), operators.GetSpecialType(SpecialType.System_Unit)));

    internal BoundStatement ExpandArray(BoundForStatement node, LabelSymbol end, LabelSymbol next)
    {
        var intType = operators.GetSpecialType(SpecialType.System_Int32);
        var arrayType = node.Iteration.ArrayType!;
        var array = services.Temporary("forArray", arrayType, false);
        var index = services.Temporary("forIndex", intType, true);
        var begin = services.Label("for_begin");
        var collection = services.Input(node.Collection);
        var body = services.Body(node.Body, end, next);
        var length = arrayType.GetMembers("Length").OfType<PropertySymbol>().Single();
        return new BoundBlockStatement([
            Declare(array, collection),
            Declare(index, Number(0, intType)),
            Mark(begin),
            new BoundConditionalGotoStatement(end, Binary(Read(index), SyntaxKind.LessThanToken,
                new BoundMemberAccessExpression(Read(array), length)), false),
            Declare(node.Local!, new BoundArrayAccessExpression(Read(array), [Read(index)], arrayType.ElementType)),
            body,
            Mark(next),
            Advance(index, Number(1, intType)),
            new BoundGotoStatement(begin, isBackward: true),
            Mark(end)
        ]);
    }

    private BoundExpression Call(MethodSymbol method, BoundExpression receiver)
        => method.IsStatic
            ? new BoundInvocationExpression(method, [services.ConvertReceiver(receiver, method.Parameters[0].Type)])
            : new BoundInvocationExpression(method, [], services.ConvertReceiver(receiver, method.ContainingType!));

    internal BoundStatement ExpandEnumeration(BoundForStatement node, LabelSymbol end, LabelSymbol next, bool dispose)
    {
        var iteration = node.Iteration;
        var get = iteration.GetEnumeratorMethod!;
        var iterator = services.Temporary("iterator", get.ReturnType, false);
        var begin = services.Label("iterator_begin");
        var collection = services.Input(node.Collection);
        var body = services.Body(node.Body, end, next);
        return new BoundBlockStatement([
            Declare(iterator, Call(get, collection), dispose),
            Mark(begin),
            new BoundConditionalGotoStatement(end, Call(iteration.MoveNextMethod!, Read(iterator)), false),
            Declare(node.Local!, Call(iteration.CurrentGetter!, Read(iterator))),
            body,
            Mark(next),
            new BoundGotoStatement(begin, isBackward: true),
            Mark(end)
        ]);
    }

    internal BoundStatement ExpandRange(BoundForStatement node, LabelSymbol end, LabelSymbol next)
    {
        var iteration = node.Iteration;
        var type = iteration.ElementType;
        var current = services.Temporary("rangeCurrent", type, true);
        var limit = services.Temporary("rangeEnd", type, false);
        var step = services.Temporary("rangeStep", type, false);
        var begin = services.Label("range_begin");
        var negative = services.Label("range_negative");
        var enter = services.Label("range_body");
        var body = services.Body(node.Body, end, next);
        var wide = type.SpecialType == SpecialType.System_Int64;
        var zero = Number(wide ? (object)0L : 0, type);
        var exclusive = iteration.RangeUpperExclusive;
        // A unit step below an exclusive signed bound cannot overflow.
        var safeAdvance = exclusive && iteration.RangeStep is BoundLiteralExpression { Value: 1 or 1L };
        var statements = ImmutableArray.CreateBuilder<BoundStatement>(16 + (node.Local is null ? 0 : 1) + (safeAdvance ? 0 : 1));
        statements.Add(Declare(current, services.Input(iteration.RangeStart!)));
        statements.Add(Declare(limit, services.Input(iteration.RangeEnd!)));
        statements.Add(Declare(step, services.Input(iteration.RangeStep!)));
        statements.Add(new BoundConditionalGotoStatement(end, Binary(Read(step), SyntaxKind.EqualsEqualsToken, zero), true));
        statements.Add(Mark(begin));
        statements.Add(new BoundConditionalGotoStatement(negative, Binary(Read(step), SyntaxKind.LessThanToken, zero), true));
        statements.Add(new BoundConditionalGotoStatement(end, Binary(Read(current),
            exclusive ? SyntaxKind.LessThanToken : SyntaxKind.LessThanOrEqualsToken, Read(limit)), false));
        statements.Add(new BoundGotoStatement(enter));
        statements.Add(Mark(negative));
        statements.Add(new BoundConditionalGotoStatement(end, Binary(Read(current),
            exclusive ? SyntaxKind.GreaterThanToken : SyntaxKind.GreaterThanOrEqualsToken, Read(limit)), false));
        statements.Add(Mark(enter));
        if (node.Local is { } local)
            statements.Add(Declare(local, Read(current)));
        statements.Add(body);
        statements.Add(Mark(next));
        if (!safeAdvance)
        {
            var min = Number(wide ? (object)long.MinValue : int.MinValue, type);
            var max = Number(wide ? (object)long.MaxValue : int.MaxValue, type);
            var overflow = new BoundIfExpression(
                Binary(Read(step), SyntaxKind.LessThanToken, zero),
                Binary(Read(current), SyntaxKind.LessThanToken, Binary(min, SyntaxKind.MinusToken, Read(step))),
                Binary(Read(current), SyntaxKind.GreaterThanToken, Binary(max, SyntaxKind.MinusToken, Read(step))));
            statements.Add(new BoundConditionalGotoStatement(end, overflow, true));
        }
        statements.Add(Advance(current, Read(step)));
        statements.Add(new BoundGotoStatement(begin, isBackward: true));
        statements.Add(Mark(end));
        return new BoundBlockStatement(statements.DrainToImmutable());
    }
}
