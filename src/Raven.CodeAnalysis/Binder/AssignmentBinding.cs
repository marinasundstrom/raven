using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface AssignmentServices : IncrementServices, ElementAssignmentServices, ConditionalChainServices, MutationBindingServices
{
    BoundExpression BindLeft(ExpressionSyntax syntax);
    bool CanSubscribe(MethodSymbol accessor, SyntaxNode syntax);
}

internal readonly struct AssignmentBinding(AssignmentServices host, Binder scope, DiagnosticBag diagnostics)
{
    internal BoundExpression Bind(ExpressionSyntax syntax, ExpressionSyntax right, SyntaxNode node,
        SyntaxKind op, BoundExpression? supplied)
    {
        if (op == SyntaxKind.EqualsToken)
            return BindCore(syntax, right, node, op, SyntaxKind.None, supplied);

        if (CompoundOperatorBinding.BinaryKind(op) is not { } binary)
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.UnsupportedOperation);
        var result = BindCore(syntax, right, node, op, binary, null);
        if (op == SyntaxKind.QuestionQuestionEqualsToken)
            return MutationBinding.GuardNullCoalescingAssignment(host, result, syntax);
        return result is BoundAssignmentExpression assignment
            ? MutationBinding.Stabilize(host, assignment, MutationBinding.GetTarget(assignment), syntax)
            : result;
    }

    private BoundExpression BindCore(ExpressionSyntax syntax, ExpressionSyntax right, SyntaxNode node,
        SyntaxKind op, SyntaxKind binary, BoundExpression? supplied)
    {
        if (syntax is DiscardExpressionSyntax)
        {
            if (binary != SyntaxKind.None)
                return Invalid(node);
            var value = supplied ?? scope.BindExpression(right);
            var type = value.Type ?? scope.Compilation.ErrorTypeSymbol;
            var discard = type.TypeKind == TypeKind.Error ? scope.Compilation.ErrorTypeSymbol : type;
            return host.Factory.CreatePatternAssignmentExpression(type, new BoundDiscardPattern(discard), value);
        }
        if (syntax is ElementAccessExpressionSyntax element)
            return ElementAssignmentBinding.Bind(host, diagnostics, scope.BindExpression(element.Expression),
                element, right, node, op, binary, supplied);

        var left = host.BindLeft(syntax);
        if (left is BoundErrorExpression)
            return left;
        if (left.Symbol is EventSymbol direct)
            return Subscribe(direct, MemberAssignmentBinding.Receiver(left), syntax, right, op, binary);
        if (left is BoundConditionalAccessExpression conditional)
        {
            if (conditional.WhenNotNull is BoundMemberAccessExpression { Member: EventSymbol guarded } member)
            {
                var call = Subscribe(guarded, member.Receiver, syntax, right, op, binary);
                if (call is BoundErrorExpression)
                    return call;
                var type = call.Type ?? scope.Compilation.ErrorTypeSymbol;
                return new BoundConditionalAccessExpression(conditional.Receiver, call,
                    type.IsNullable ? type : type.GetNullableType());
            }
            if (syntax is ConditionalAccessExpressionSyntax chain)
                return ConditionalChainBinding.Assign(host, diagnostics, chain, conditional.Receiver, right, node, op);
        }

        if (binary != SyntaxKind.None &&
            InstanceOperatorBinding.Bind(host, scope, diagnostics, left, right, syntax, op, false) is { } instance)
            return instance;
        if (left is BoundDereferenceExpression or BoundLocalAccess or BoundParameterAccess)
            return VariableAssignmentBinding.Bind(host, diagnostics, left, syntax, right, node, binary, supplied);
        return MemberAssignmentBinding.Bind(host, diagnostics, left, syntax, right, supplied, binary);
    }

    // Conditional chains already captured the receiver. Rebinding the syntax would evaluate it twice.
    internal BoundExpression BoundTarget(BoundExpression left, ExpressionSyntax right, SyntaxNode node,
        ConditionalAccessExpressionSyntax syntax, SyntaxKind op)
    {
        var binary = SyntaxKind.None;
        if (op != SyntaxKind.EqualsToken)
        {
            if (CompoundOperatorBinding.BinaryKind(op) is not { } kind)
                return host.Factory.ErrorExpression(reason: BoundExpressionReason.UnsupportedOperation);
            binary = kind;
            if (InstanceOperatorBinding.Bind(host, scope, diagnostics, left, right, syntax, op, false) is { } instance)
                return instance;
        }

        return left switch
        {
            BoundArrayAccessExpression array => ElementAssignmentBinding.ArrayStore(host, array, right, binary, null),
            BoundIndexerAccessExpression indexer => ElementAssignmentBinding.IndexerStore(host, diagnostics, indexer, right, node, binary, null),
            { Symbol: FieldSymbol or PropertySymbol } => MemberAssignmentBinding.Bind(host, diagnostics, left, syntax, right, null, binary),
            _ => Invalid(node)
        };
    }

    private BoundExpression Subscribe(EventSymbol symbol, BoundExpression? receiver, ExpressionSyntax syntax,
        ExpressionSyntax right, SyntaxKind op, SyntaxKind binary)
    {
        if (op is not (SyntaxKind.PlusEqualsToken or SyntaxKind.MinusEqualsToken))
        {
            diagnostics.ReportEventCanOnlyBeUsedWithPlusOrMinus(symbol.Name, syntax.GetLocation());
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
        }
        var type = symbol.Type;
        var value = host.Right(right, type, binary);
        if (value is BoundErrorExpression)
            return value;
        var converted = host.ConvertResult(value, type, right);
        if (converted is BoundErrorExpression)
            return converted;
        var accessor = op == SyntaxKind.PlusEqualsToken ? symbol.AddMethod : symbol.RemoveMethod;
        if (accessor is null)
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
        if (!host.CanSubscribe(accessor, syntax))
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.Inaccessible);
        return new BoundInvocationExpression(accessor, [converted], receiver);
    }

    private BoundExpression Invalid(SyntaxNode node)
    {
        diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(node.GetLocation());
        return host.Factory.ErrorExpression(reason: BoundExpressionReason.UnsupportedOperation);
    }
}
