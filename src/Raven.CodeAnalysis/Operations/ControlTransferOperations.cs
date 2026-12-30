using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal sealed class ReturnOperationImplementation(
    SemanticModel semanticModel,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Return, syntax, null, isImplicit), ReturnOperation
{
    public Operation? ReturnedValue => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, (Syntax as ReturnStatementSyntax)?.Expression);
}

internal sealed class ReturnExpressionOperationImplementation(
    SemanticModel semanticModel,
    BoundReturnExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ReturnExpression, syntax, bound.Type, isImplicit), ReturnOperation
{
    public Operation? ReturnedValue => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, Syntax switch
        {
            ReturnExpressionSyntax value => value.Expression,
            MacroExpansionExpressionSyntax macro => macro.Expression,
            _ => null
        });
}

internal sealed class YieldOperationImplementation(
    SemanticModel semanticModel,
    BoundYieldStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Yield, syntax, null, isImplicit), YieldOperation
{
    public Operation? ReturnedValue => OperationUtilities.FirstChild(ChildOperations);

    public bool IsDelegating => bound.Iteration is not null;

    public TypeSymbol ElementType => bound.ElementType;

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, (Syntax as YieldStatementSyntax)?.Expression);
}

internal sealed class YieldExpressionOperationImplementation(
    SemanticModel semanticModel,
    BoundYieldExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.YieldExpression, syntax, bound.Type, isImplicit), YieldOperation
{
    public Operation? ReturnedValue => OperationUtilities.FirstChild(ChildOperations);

    public bool IsDelegating => bound.Iteration is not null;

    public TypeSymbol ElementType => bound.ElementType;

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, (Syntax as YieldExpressionSyntax)?.Expression);
}

internal sealed class ThrowOperationImplementation(
    SemanticModel semanticModel,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Throw, syntax, null, isImplicit), ThrowOperation
{
    public Operation? Exception => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, (Syntax as ThrowStatementSyntax)?.Expression);
}

internal sealed class ThrowExpressionOperationImplementation(
    SemanticModel semanticModel,
    BoundThrowExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ThrowExpression, syntax, bound.Type, isImplicit), ThrowOperation
{
    public Operation? Exception => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, (Syntax as ThrowExpressionSyntax)?.Expression);
}
