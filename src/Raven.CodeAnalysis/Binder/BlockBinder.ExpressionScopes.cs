using System;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    private TargetTypeFrame? _currentTarget;
    private bool _allowReturnsInExpression;
    private bool _allowReturnsInBlockExpressionsOnly;

    public BlockBinder(Symbol containingSymbol, Binder parent) : base(containingSymbol, parent)
    {
        // A frame with a null type masks outer targets. Only an absent frame permits lookup in the parent.
        if (parent is BlockBinder block)
            _currentTarget = block._currentTarget;
    }

    protected override TypeSymbol? GetScopedTargetType(SyntaxNode node) => _currentTarget?.ForNode(node);

    TargetTypeFrame? ContextualTypeServices.CurrentTarget => _currentTarget;

    public BoundExpression BindExpression(ExpressionSyntax syntax, bool allowReturn, bool allowReturnInBlockExpressionsOnly = false)
    {
        using var scope = EnterExecutionScope();
        return BindWithReturnContext(syntax, allowReturn, allowReturnInBlockExpressionsOnly);
    }

    // The execution gate is held by the caller, including through virtual dispatch.
    private BoundExpression BindWithReturnContext(ExpressionSyntax syntax, bool allowReturn, bool allowReturnInBlockExpressionsOnly)
    {
        var previousAllowReturn = _allowReturnsInExpression;
        var previousAllowReturnInBlocksOnly = _allowReturnsInBlockExpressionsOnly;
        _allowReturnsInExpression = allowReturn;
        _allowReturnsInBlockExpressionsOnly = allowReturnInBlockExpressionsOnly;
        try
        {
            return BindExpression(syntax);
        }
        finally
        {
            _allowReturnsInExpression = previousAllowReturn;
            _allowReturnsInBlockExpressionsOnly = previousAllowReturnInBlocksOnly;
        }
    }

    public TargetTypeScope PushTargetType(TypeSymbol? targetType)
        => PushTargetTypeCore(new TargetTypeFrame(targetType, Root: null, AppliesToDescendants: true));

    internal TargetTypeScope PushTargetType(TypeSymbol? targetType, ExpressionSyntax root)
        => PushTargetTypeCore(new TargetTypeFrame(targetType, root, AppliesToDescendants: false));

    private TargetTypeScope PushTargetTypeCore(TargetTypeFrame frame)
    {
        Monitor.Enter(_executionGate);
        var previous = _currentTarget;
        _currentTarget = frame;
        return new TargetTypeScope(this, previous);
    }

    private void RestoreTargetType(TargetTypeFrame? previous)
    {
        _currentTarget = previous;
        Monitor.Exit(_executionGate);
    }

    protected override BoundExpression BindExpressionWithTargetType(
        ExpressionSyntax syntax,
        TypeSymbol? targetType,
        bool allowReturn = true,
        bool allowReturnInBlockExpressionsOnly = false)
    {
        if (targetType is null)
            return BindExpression(syntax, allowReturn, allowReturnInBlockExpressionsOnly);

        using var scope = PushTargetType(targetType, syntax);
        return BindWithReturnContext(syntax, allowReturn, allowReturnInBlockExpressionsOnly);
    }

    internal BoundExpression BindExpressionWithTargetTypeForSemanticQuery(
        ExpressionSyntax syntax,
        TypeSymbol targetType,
        bool applyAssignmentConversion = true)
    {
        var expression = BindExpressionWithTargetType(syntax, targetType);
        if (expression is BoundMethodGroupExpression methodGroup)
            return ConvertMethodGroupToDelegate(methodGroup, targetType, syntax);

        return applyAssignmentConversion && IsAssignable(targetType, expression, out var conversion)
            ? ApplyConversion(expression, targetType, conversion, syntax)
            : expression;
    }

    private BoundExpression BindExpressionWithoutTargetType(
        ExpressionSyntax syntax,
        bool allowReturn = true,
        bool allowReturnInBlockExpressionsOnly = false)
    {
        using var scope = PushTargetType(null);
        return BindWithReturnContext(syntax, allowReturn, allowReturnInBlockExpressionsOnly);
    }

    public readonly struct TargetTypeScope(BlockBinder binder, TargetTypeFrame? previous) : IDisposable
    {
        public void Dispose() => binder.RestoreTargetType(previous);
    }
}
