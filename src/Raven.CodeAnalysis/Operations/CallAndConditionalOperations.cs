using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal sealed class ConditionalOperationImplementation(
    SemanticModel semanticModel,
    BoundNode bound,
    SyntaxNode syntax,
    TypeSymbol? type,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Conditional, syntax, type, isImplicit), ConditionalOperation
{
    private Operation? _condition;

    public Operation? Condition
    {
        get
        {
            _ = ChildOperations;
            return _condition;
        }
    }

    private Operation? _whenTrue;

    public Operation? WhenTrue
    {
        get
        {
            _ = ChildOperations;
            return _whenTrue;
        }
    }

    private Operation? _whenFalse;

    public Operation? WhenFalse
    {
        get
        {
            _ = ChildOperations;
            return _whenFalse;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        switch (Syntax)
        {
            case IfStatementSyntax statement:
                _condition = SemanticModel.GetOperation(statement.Condition);
                _whenTrue = SemanticModel.GetOperation(statement.ThenStatement);
                _whenFalse = GetOptionalOperation(statement.ElseClause?.Statement);
                break;
            case IfPatternStatementSyntax patternStatement:
                if (bound is BoundIfStatement conditional)
                    _condition = OperationUtilities.CreateOperationFromBound(SemanticModel, conditional.Condition, patternStatement.Expression);
                _whenTrue = SemanticModel.GetOperation(patternStatement.ThenStatement);
                _whenFalse = GetOptionalOperation(patternStatement.ElseClause?.Statement);
                break;
            case IfExpressionSyntax expression:
                _condition = SemanticModel.GetOperation(expression.Condition);
                _whenTrue = SemanticModel.GetOperation(expression.Expression);
                _whenFalse = GetOptionalOperation(expression.ElseClause?.Expression);
                break;
            case IfPatternExpressionSyntax patternExpression:
                if (bound is BoundIfExpression conditionalExpression)
                    _condition = OperationUtilities.CreateOperationFromBound(SemanticModel, conditionalExpression.Condition, patternExpression.Value);
                _whenTrue = SemanticModel.GetOperation(patternExpression.Expression);
                _whenFalse = GetOptionalOperation(patternExpression.ElseClause?.Expression);
                break;
        }

        return ImmutableArray.CreateBuilder<Operation>(3)
            .AddIfNotNull(_condition)
            .AddIfNotNull(_whenTrue)
            .AddIfNotNull(_whenFalse)
            .DrainToImmutable();
    }

    private Operation? GetOptionalOperation(SyntaxNode? node)
        => node is null ? null : SemanticModel.GetOperation(node);
}

internal sealed class ConditionalAccessOperationImplementation(
    SemanticModel semanticModel,
    BoundExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ConditionalAccess, syntax, bound.Type, isImplicit), ConditionalAccessOperation
{
    private Operation? _receiver;

    public Operation? Receiver
    {
        get
        {
            _ = ChildOperations;
            return _receiver;
        }
    }

    private Operation? _whenNotNull;

    public Operation? WhenNotNull
    {
        get
        {
            _ = ChildOperations;
            return _whenNotNull;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        switch (bound)
        {
            case BoundConditionalAccessExpression access:
                _receiver = OperationUtilities.CreateOperationFromBound(SemanticModel, access.Receiver, Syntax);
                _whenNotNull = OperationUtilities.CreateOperationFromBound(SemanticModel, access.WhenNotNull, Syntax);
                break;
            case BoundCarrierConditionalAccessExpression carrier:
                _receiver = OperationUtilities.CreateOperationFromBound(SemanticModel, carrier.Receiver, Syntax);
                _whenNotNull = OperationUtilities.CreateOperationFromBound(SemanticModel, carrier.WhenPresent, Syntax);
                break;
            default:
                if (Syntax is ConditionalAccessExpressionSyntax conditional)
                {
                    _receiver = SemanticModel.GetOperation(conditional.Expression);
                    _whenNotNull = SemanticModel.GetOperation(conditional.WhenNotNull);
                }
                else if (Syntax is TryExpressionSyntax attempt)
                {
                    _receiver = SemanticModel.GetOperation(attempt.Expression);
                }
                break;
        }

        return ImmutableArray.CreateBuilder<Operation>(2)
            .AddIfNotNull(_receiver)
            .AddIfNotNull(_whenNotNull)
            .DrainToImmutable();
    }
}

internal sealed class AwaitOperationImplementation(
    SemanticModel semanticModel,
    BoundAwaitExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Await, syntax, bound.Type, isImplicit), AwaitOperation
{
    public Operation? Operation => OperationUtilities.FirstChild(ChildOperations);

    public MethodSymbol GetAwaiterMethod => bound.GetAwaiterMethod;

    public MethodSymbol GetResultMethod => bound.GetResultMethod;

    public PropertySymbol IsCompletedProperty => bound.IsCompletedProperty;

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, (Syntax as PrefixOperatorExpressionSyntax)?.Expression);
}

internal sealed class ArgumentOperationImplementation(
    SemanticModel semanticModel,
    BoundExpression bound,
    ArgumentSyntax syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Argument, syntax, bound.Type, isImplicit), ArgumentOperation
{
    public Operation? Value => OperationUtilities.FirstChild(ChildOperations);

    public string? Name { get; } = syntax.NameColon?.Name is IdentifierNameSyntax identifier
        ? identifier.Identifier.ValueText
        : null;

    public bool IsNamed => Name is not null;

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, ((ArgumentSyntax)Syntax).Expression);
}

internal sealed class InvocationOperationImplementation(
    SemanticModel semanticModel,
    BoundInvocationExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Invocation, syntax, bound.Type, isImplicit), InvocationOperation
{
    public MethodSymbol TargetMethod => bound.Method;

    private Operation? _instance;

    public Operation? Instance
    {
        get
        {
            _ = ChildOperations;
            return _instance;
        }
    }

    private ImmutableArray<Operation> _arguments;

    public ImmutableArray<Operation> Arguments
    {
        get
        {
            _ = ChildOperations;
            return _arguments;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (!TargetMethod.IsStatic)
            _instance = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Receiver, Syntax);

        _arguments = Syntax is InvocationExpressionSyntax invocation
            ? OperationUtilities.CreateChildOperations(SemanticModel, invocation.ArgumentList.Arguments)
            : [];

        return _instance is null ? _arguments : _arguments.Insert(0, _instance);
    }
}
