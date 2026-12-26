using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using BoundOperator = Raven.CodeAnalysis.BinaryOperatorKind;

namespace Raven.CodeAnalysis.Operations;

internal sealed class UnaryOperationImplementation(
    SemanticModel semanticModel,
    BoundUnaryExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Unary, syntax, bound.Type, isImplicit), UnaryOperation
{
    internal BoundUnaryOperator Operator { get; } = bound.Operator;

    public bool IsChecked => Operator.OperatorKind == BoundUnaryOperatorKind.CheckedUnaryMinus;

    public Operation? Operand => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore() =>
        OperationUtilities.ExpressionChild(SemanticModel, Syntax switch
        {
            PrefixOperatorExpressionSyntax prefix => prefix.Expression,
            PostfixOperatorExpressionSyntax postfix => postfix.Expression,
            _ => null
        });
}

internal abstract class BinaryOperandsOperationBase(
    SemanticModel semanticModel, OperationKind kind, SyntaxNode syntax, TypeSymbol? type, bool isImplicit)
    : OperationBase(semanticModel, kind, syntax, type, isImplicit)
{
    private Operation? _left;
    private Operation? _right;

    public Operation? Left
    {
        get
        {
            _ = ChildOperations;
            return _left;
        }
    }

    public Operation? Right
    {
        get
        {
            _ = ChildOperations;
            return _right;
        }
    }

    protected ImmutableArray<Operation> BindOperands(ExpressionSyntax? left, ExpressionSyntax? right)
    {
        _left = left is null ? null : SemanticModel.GetOperation(left);
        _right = right is null ? null : SemanticModel.GetOperation(right);
        if (_left is null)
            return OperationUtilities.OneOrNone(_right);

        return _right is null ? [_left] : [_left, _right];
    }
}

internal sealed class BinaryOperationImplementation(
    SemanticModel semanticModel,
    BoundBinaryExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : BinaryOperandsOperationBase(semanticModel, OperationKind.Binary, syntax, bound.Type, isImplicit), BinaryOperation
{
    internal BoundBinaryOperator Operator { get; } = bound.Operator;

    public BinaryOperatorKind OperatorKind => OperationClassification.Binary(Operator.OperatorKind);

    public bool IsLifted => (Operator.OperatorKind & BoundOperator.Lifted) != BoundOperator.None;

    public bool IsChecked => (Operator.OperatorKind & BoundOperator.Checked) != BoundOperator.None;

    public MethodSymbol? OperatorMethod => Operator.MethodSymbol;

    protected override ImmutableArray<Operation> GetChildrenCore() =>
        Syntax is InfixOperatorExpressionSyntax expression ? BindOperands(expression.Left, expression.Right) : [];
}

internal sealed class CoalesceOperationImplementation(
    SemanticModel semanticModel,
    BoundNullCoalesceExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : BinaryOperandsOperationBase(semanticModel, OperationKind.Coalesce, syntax, bound.Type, isImplicit), CoalesceOperation
{
    public BinaryOperatorKind OperatorKind => BinaryOperatorKind.None;

    public bool IsLifted => false;

    public bool IsChecked => false;

    public MethodSymbol? OperatorMethod => null;

    protected override ImmutableArray<Operation> GetChildrenCore() =>
        Syntax is NullCoalesceExpressionSyntax expression ? BindOperands(expression.Left, expression.Right) : [];
}

internal sealed class NameOfOperationImplementation(
    SemanticModel semanticModel,
    BoundNameOfExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.NameOf, syntax, bound.StringType, isImplicit), NameOfOperation
{
    public string Name { get; } = bound.Name;

    public Operation? Operand => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore() =>
        OperationUtilities.ExpressionChild(SemanticModel, (Syntax as NameOfExpressionSyntax)?.Operand);
}

internal sealed class ParenthesizedOperationImplementation(
    SemanticModel semanticModel,
    BoundParenthesizedExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Parenthesized, syntax, bound.Type, isImplicit), ParenthesizedOperation
{
    public Operation? Operand => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore() =>
        OperationUtilities.ExpressionChild(SemanticModel, Syntax switch
        {
            CheckedExpressionSyntax checkedExpression => checkedExpression.Expression,
            ParenthesizedExpressionSyntax group => group.Expression,
            _ => null
        });
}

internal sealed class ConversionOperationImplementation(
    SemanticModel semanticModel,
    BoundExpression bound,
    Conversion conversion,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Conversion, syntax, bound.Type, isImplicit), ConversionOperation
{
    public Conversion Conversion { get; } = conversion;

    public bool IsChecked => bound is BoundConversionExpression { IsChecked: true };

    public Operation? Operand => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var operand = Syntax switch
        {
            CastExpressionSyntax cast => SemanticModel.GetOperation(cast.Expression),
            AsExpressionSyntax safeCast => SemanticModel.GetOperation(safeCast.Expression),
            _ => OperationUtilities.CreateOperationFromBound(SemanticModel, bound switch
            {
                BoundConversionExpression conversionExpression => conversionExpression.Expression,
                BoundAsExpression boundAs => boundAs.Expression,
                _ => null
            }, Syntax)
        };

        return OperationUtilities.OneOrNone(operand);
    }
}

internal sealed class PropagationOperationImplementation(
    SemanticModel semanticModel,
    BoundPropagateExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Propagate, syntax, bound.Type, isImplicit), PropagationOperation
{
    public TypeSymbol OkType => bound.OkType;

    public TypeSymbol? ErrorType => bound.ErrorType;

    public NamedTypeSymbol EnclosingResultType => bound.EnclosingResultType;

    public MethodSymbol EnclosingErrorConstructor => bound.EnclosingErrorConstructor;

    public Operation? Operand => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore() =>
        OperationUtilities.OneOrNone(OperationUtilities.CreateOperationFromBound(
            SemanticModel, bound.Operand, (Syntax as PropagateExpressionSyntax)?.Expression ?? Syntax));
}

internal sealed class DereferenceOperationImplementation(
    SemanticModel semanticModel,
    BoundDereferenceExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Dereference, syntax, bound.Type, isImplicit), DereferenceOperation
{
    public Operation? Operand => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore() =>
        OperationUtilities.OneOrNone(OperationUtilities.CreateOperationFromBound(
            SemanticModel, bound.Reference, (Syntax as PrefixOperatorExpressionSyntax)?.Expression ?? Syntax));
}
