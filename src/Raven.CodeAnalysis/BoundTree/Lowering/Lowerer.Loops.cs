using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : LoopLoweringServices
{
    // Array and signed-range expansion belong to the bounded portable emitter. Ordinary .NET
    // lowering retains for-loops for its established iteration/closure handling.
    private bool _lowerPortableArrays;
    private bool _lowerPortableRanges;

    internal static BoundBlockStatement LowerPortableLoops(MethodSymbol owner, BoundBlockStatement body, bool arrays, bool ranges)
        => (BoundBlockStatement)new PortableLoopRewriter(owner, arrays, ranges).VisitStatement(body)!;

    private sealed class PortableLoopRewriter(MethodSymbol owner, bool arrays, bool ranges) : BoundTreeRewriter
    {
        private readonly Lowerer lowerer = new(owner, null) { _lowerPortableArrays = arrays, _lowerPortableRanges = ranges };

        public override BoundNode? VisitForStatement(BoundForStatement node)
            => lowerer.CanLowerPortableFor(node) ? lowerer.Loops.ExpandFor(node) : base.VisitForStatement(node);

        public override BoundNode? VisitLabeledStatement(BoundLabeledStatement node)
            => lowerer.Loops.RewriteLabeled(node, forOnly: true) ?? base.VisitLabeledStatement(node);

        // Function bodies are planned separately under their own symbol and scope.
        public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;
    }

    private LoopLowering? _loops;
    private LoopLowering Loops => _loops ??= new LoopLowering(this, this);

    LabelSymbol LoopLoweringServices.CreateLoopLabel(string prefix) => CreateLabel(prefix);

    bool LoopLoweringServices.CanExpand(BoundForStatement node) => CanLowerPortableFor(node);

    private bool CanLowerPortableFor(BoundForStatement node) => node.Iteration?.Kind switch
    {
        ForIterationKind.Array => CanLowerArrayFor(node),
        ForIterationKind.Range => CanLowerRangeFor(node),
        ForIterationKind.Generic => CanLowerScopedEnumeration(node),
        _ => false
    };

    BoundStatement LoopLoweringServices.VisitRetainedFor(BoundForStatement node)
        => (BoundStatement)base.VisitForStatement(node)!;

    BoundStatement LoopLoweringServices.ExpandFor(BoundForStatement node, LabelSymbol end, LabelSymbol next)
        => node.Iteration.Kind switch
        {
            ForIterationKind.Generic => LowerPortableEnumeration(node, end, next, dispose: true),
            ForIterationKind.Range => LowerRangeForStatement(node, end, next),
            _ => LowerArrayForStatement(node, end, next)
        };

    private bool CanLowerArrayFor(BoundForStatement node) =>
        _lowerPortableArrays && _containingSymbol.ContainingAssembly is SourceAssemblySymbol &&
        node.Iteration is { Kind: ForIterationKind.Array, ArrayType: { Rank: 1 } array } &&
        node.Local is { } local && SymbolEqualityComparer.Default.Equals(local.Type, array.ElementType);

    public override BoundNode? VisitForStatement(BoundForStatement node) => Loops.RewriteFor(node);

    private BoundStatement LowerArrayForStatement(BoundForStatement node, LabelSymbol breakLabel, LabelSymbol continueLabel)
    {
        var compilation = ((SourceAssemblySymbol)_containingSymbol.ContainingAssembly!).Compilation;
        var intType = compilation.GetSpecialType(SpecialType.System_Int32);
        var unitType = compilation.GetSpecialType(SpecialType.System_Unit);
        var arrayType = node.Iteration.ArrayType!;
        var array = CreateTempLocal("forArray", arrayType, isMutable: false);
        var index = CreateTempLocal("forIndex", intType, isMutable: true);
        var begin = CreateLabel("for_begin");
        var collection = (BoundExpression)VisitExpression(node.Collection)!;
        var body = Loops.VisitBody(node.Body, breakLabel, continueLabel);
        BoundExpression Number(int value) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, intType);
        BoundExpression Binary(BoundExpression left, SyntaxKind kind, BoundExpression right)
        {
            if (!BoundBinaryOperator.TryLookup(compilation, kind, left.Type, right.Type, out var op))
                throw new InvalidOperationException("Missing built-in vector-loop operator");
            return new BoundBinaryExpression(left, op, right);
        }
        var length = arrayType.GetMembers("Length").OfType<PropertySymbol>().Single();
        return new BoundBlockStatement([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(array, collection)]),
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(index, Number(0))]),
            CreateLabelStatement(begin),
            new BoundConditionalGotoStatement(breakLabel,
                Binary(new BoundLocalAccess(index), SyntaxKind.LessThanToken,
                    new BoundMemberAccessExpression(new BoundLocalAccess(array), length)), jumpIfTrue: false),
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(node.Local!,
                new BoundArrayAccessExpression(new BoundLocalAccess(array), [new BoundLocalAccess(index)], arrayType.ElementType))]),
            body,
            CreateLabelStatement(continueLabel),
            new BoundAssignmentStatement(new BoundLocalAssignmentExpression(index, new BoundLocalAccess(index),
                Binary(new BoundLocalAccess(index), SyntaxKind.PlusToken, Number(1)), unitType)),
            new BoundGotoStatement(begin, isBackward: true),
            CreateLabelStatement(breakLabel)
        ]);
    }

    public override BoundNode? VisitWhileStatement(BoundWhileStatement node) => Loops.RewriteWhile(node);

    public override BoundNode? VisitLoopStatement(BoundLoopStatement node) => Loops.RewriteLoop(node);

    public override BoundNode? VisitLabeledStatement(BoundLabeledStatement node)
        => Loops.RewriteLabeled(node, forOnly: false) ?? base.VisitLabeledStatement(node);

    public override BoundNode? VisitBreakStatement(BoundBreakStatement node)
        => Loops.Transfer(node.TargetLabel, isContinue: false) ?? base.VisitBreakStatement(node);

    public override BoundNode? VisitContinueStatement(BoundContinueStatement node)
        => Loops.Transfer(node.TargetLabel, isContinue: true) ?? base.VisitContinueStatement(node);

    public override BoundNode? VisitBreakExpression(BoundBreakExpression node)
        => Loops.TransferExpression(node.TargetLabel, false, node.Type!) ?? base.VisitBreakExpression(node);

    public override BoundNode? VisitContinueExpression(BoundContinueExpression node)
        => Loops.TransferExpression(node.TargetLabel, true, node.Type!) ?? base.VisitContinueExpression(node);
}
