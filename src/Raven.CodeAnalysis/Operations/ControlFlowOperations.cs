using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal abstract class LoopOperationBase(
    SemanticModel semanticModel, OperationKind kind, SyntaxNode syntax, bool isImplicit)
    : OperationBase(semanticModel, kind, syntax, null, isImplicit), LoopOperation
{
    private Operation? _body;

    public Operation? Body
    {
        get
        {
            _ = ChildOperations;
            return _body;
        }
    }

    protected Operation? BindBody(StatementSyntax statement)
        => _body = SemanticModel.GetOperation(statement);
}

internal sealed class WhileLoopOperationImplementation(
    SemanticModel semanticModel,
    BoundWhileStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : LoopOperationBase(semanticModel, OperationKind.WhileLoop, syntax, isImplicit), WhileLoopOperation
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

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        Operation? body;
        switch (Syntax)
        {
            case WhileStatementSyntax statement:
                _condition = SemanticModel.GetOperation(statement.Condition);
                body = BindBody(statement.Statement);
                break;
            case WhilePatternStatementSyntax pattern:
                _condition = OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Condition, pattern.Expression);
                body = BindBody(pattern.Statement);
                break;
            default:
                return [];
        }

        return ImmutableArray.CreateBuilder<Operation>(2)
            .AddIfNotNull(_condition)
            .AddIfNotNull(body)
            .DrainToImmutable();
    }
}

internal sealed class LoopStatementOperationImplementation(
    SemanticModel semanticModel,
    SyntaxNode syntax,
    bool isImplicit)
    : LoopOperationBase(semanticModel, OperationKind.Loop, syntax, isImplicit)
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax is LoopStatementSyntax statement ? OperationUtilities.OneOrNone(BindBody(statement.Statement)) : [];
}

internal sealed class ForLoopOperationImplementation(
    SemanticModel semanticModel,
    BoundForStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : LoopOperationBase(semanticModel, OperationKind.ForLoop, syntax, isImplicit), ForLoopOperation
{
    private Operation? _collection;

    public Operation? Collection
    {
        get
        {
            _ = ChildOperations;
            return _collection;
        }
    }

    private Operation? _pattern;

    public Operation? Pattern
    {
        get
        {
            _ = ChildOperations;
            return _pattern;
        }
    }

    public TypeSymbol ElementType => bound.Iteration.ElementType;

    public LocalSymbol? Local => (Syntax as ForStatementSyntax)?.Target switch
    {
        IdentifierNameSyntax => bound.Local,
        VariablePatternSyntax
        {
            BindingKeyword.Kind: SyntaxKind.None,
            Designation: TypedVariableDesignationSyntax { Designation: SingleVariableDesignationSyntax }
        } => bound.Local,
        _ => null
    };

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (Syntax is not ForStatementSyntax statement)
            return [];

        _collection = SemanticModel.GetOperation(statement.Expression);
        if (statement.Target is PatternSyntax pattern)
            _pattern = SemanticModel.GetOperation(pattern);

        return ImmutableArray.CreateBuilder<Operation>(_pattern is null ? 2 : 3)
            .AddIfNotNull(_collection)
            .AddIfNotNull(_pattern)
            .AddIfNotNull(BindBody(statement.Body))
            .DrainToImmutable();
    }
}

internal sealed class TupleOperationImplementation(
    SemanticModel semanticModel,
    BoundTupleExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Tuple, syntax, bound.Type, isImplicit), TupleOperation
{
    public ImmutableArray<Operation> Elements => ChildOperations;

    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax is TupleExpressionSyntax tuple ? OperationUtilities.CreateChildOperations(SemanticModel, tuple.Arguments) : [];
}

internal sealed class TryOperationImplementation(
    SemanticModel semanticModel,
    BoundTryStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Try, syntax, null, isImplicit), TryOperation
{
    private Operation? _body;

    public Operation? Body
    {
        get
        {
            _ = ChildOperations;
            return _body;
        }
    }

    private ImmutableArray<CatchClauseOperation> _catches;

    public ImmutableArray<CatchClauseOperation> Catches
    {
        get
        {
            _ = ChildOperations;
            return _catches;
        }
    }

    private Operation? _finally;

    public Operation? Finally
    {
        get
        {
            _ = ChildOperations;
            return _finally;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (Syntax is not TryStatementSyntax statement)
        {
            _catches = [];
            return [];
        }

        _body = SemanticModel.GetOperation(statement.Block);
        var clauses = statement.CatchClauses;
        var count = Math.Min(bound.CatchClauses.Length, clauses.Count);
        var catches = ImmutableArray.CreateBuilder<CatchClauseOperation>(count);
        var children = ImmutableArray.CreateBuilder<Operation>(count + 2);
        children.AddIfNotNull(_body);
        for (var i = 0; i < count; i++)
        {
            var handler = new CatchClauseOperationImplementation(SemanticModel, bound.CatchClauses[i], clauses[i], isImplicit: false);
            catches.Add(handler);
            children.Add(handler);
        }

        _catches = catches.DrainToImmutable();
        if (statement.FinallyClause is { } cleanup)
        {
            _finally = SemanticModel.GetOperation(cleanup.Block);
            children.AddIfNotNull(_finally);
        }

        return children.DrainToImmutable();
    }
}

internal sealed class LockOperationImplementation(
    SemanticModel semanticModel,
    SyntaxNode syntax,
    bool isImplicit)
    : BinaryOperandsOperationBase(semanticModel, OperationKind.Lock, syntax, null, isImplicit), LockOperation
{
    public Operation? LockedValue => Left;

    public Operation? Body => Right;

    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax is LockStatementSyntax statement ? BindOperands(statement.Expression, statement.Statement) : [];
}

internal sealed class CatchClauseOperationImplementation(
    SemanticModel semanticModel,
    BoundCatchClause bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.CatchClause, syntax, bound.ExceptionType, isImplicit), CatchClauseOperation
{
    public TypeSymbol ExceptionType => bound.ExceptionType;

    public LocalSymbol? Local => bound.Local;

    public Operation? Body => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax is CatchClauseSyntax clause ? OperationUtilities.OneOrNone(SemanticModel.GetOperation(clause.Block)) : [];
}

internal sealed class TryExpressionOperationImplementation(
    SemanticModel semanticModel,
    BoundTryExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.TryExpression, syntax, bound.Type, isImplicit), TryExpressionOperation
{
    public Operation? Operation => OperationUtilities.FirstChild(ChildOperations);

    public TypeSymbol ExceptionType => bound.ExceptionType;

    public MethodSymbol OkConstructor => bound.OkConstructor;

    public MethodSymbol ErrorConstructor => bound.ErrorConstructor;

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, (Syntax as TryExpressionSyntax)?.Expression);
}
