using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal sealed class ObjectCreationOperationImplementation(
    SemanticModel semanticModel,
    BoundObjectCreationExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ObjectCreation, syntax, bound.Type, isImplicit), ObjectCreationOperation
{
    public MethodSymbol? Constructor => bound.Constructor;

    private ImmutableArray<Operation> _arguments;

    public ImmutableArray<Operation> Arguments
    {
        get
        {
            _ = ChildOperations;
            return _arguments;
        }
    }

    private Operation? _initializer;

    public Operation? Initializer
    {
        get
        {
            _ = ChildOperations;
            return _initializer;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        SyntaxNode? source;
        if (Syntax is InvocationExpressionSyntax invocation)
        {
            _arguments = OperationUtilities.CreateChildOperations(SemanticModel, invocation.ArgumentList.Arguments);
            source = invocation.Initializer;
        }
        else
        {
            _arguments = [];
            source = Syntax as WithExpressionSyntax;
        }

        if (source is not null && bound.Initializer is { } initializer)
            _initializer = OperationFactory.Create(SemanticModel, source, initializer);

        return _initializer is null ? _arguments : _arguments.Add(_initializer);
    }
}

internal sealed class ObjectInitializerOperationImplementation(
    SemanticModel semanticModel,
    BoundObjectInitializer bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ObjectInitializer, syntax, null, isImplicit), ObjectInitializerOperation
{
    public ImmutableArray<Operation> Entries => ChildOperations;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var entries = ImmutableArray.CreateRange(bound.Entries);
        var builder = ImmutableArray.CreateBuilder<Operation>(entries.Length);
        for (var i = 0; i < entries.Length; i++)
        {
            var entry = entries[i];
            var source = Syntax switch
            {
                ObjectInitializerExpressionSyntax initializer when initializer.Entries.Count == entries.Length =>
                    initializer.Entries[i],
                WithExpressionSyntax update when update.Entries.Count == entries.Length =>
                    update.Entries[i],
                _ => SemanticModel.GetSyntax(entry) ?? Syntax
            };
            builder.AddIfNotNull(OperationFactory.Create(SemanticModel, source, entry));
        }

        return builder.DrainToImmutable();
    }
}

internal sealed class ObjectInitializerAssignmentOperationImplementation(
    SemanticModel semanticModel,
    BoundObjectInitializerAssignmentEntry bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ObjectInitializerAssignment, syntax, null, isImplicit), ObjectInitializerAssignmentOperation
{
    public Symbol Member => bound.Member;

    public SyntaxKind OperatorTokenKind => bound.OperatorTokenKind;

    public Operation? Value => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var fallback = Syntax switch
        {
            ObjectInitializerAssignmentEntrySyntax assignment => assignment.Expression,
            WithAssignmentSyntax update => update.Expression,
            ObjectInitializerExpressionEntrySyntax entry => entry.Expression,
            WithExpressionEntrySyntax expression => expression.Expression,
            _ => Syntax
        };

        return OperationUtilities.OneOrNone(OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Value, fallback));
    }
}

internal sealed class ObjectInitializerExpressionEntryOperationImplementation(
    SemanticModel semanticModel,
    BoundObjectInitializerExpressionEntry bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ObjectInitializerExpressionEntry, syntax, null, isImplicit), ObjectInitializerExpressionEntryOperation
{
    public Operation? Expression => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var fallback = Syntax switch
        {
            ObjectInitializerExpressionEntrySyntax entry => entry.Expression,
            WithExpressionEntrySyntax expression => expression.Expression,
            _ => Syntax
        };

        return OperationUtilities.OneOrNone(OperationUtilities.CreateOperationFromBound(SemanticModel, bound.Expression, fallback));
    }
}

internal sealed class WithOperationImplementation(
    SemanticModel semanticModel,
    BoundWithExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.With, syntax, bound.Type, isImplicit), WithOperation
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

    private ImmutableArray<Operation> _values;

    public ImmutableArray<Operation> Values
    {
        get
        {
            _ = ChildOperations;
            return _values;
        }
    }

    public ImmutableArray<Symbol> Members { get; } = GetMembers(bound);

    private static ImmutableArray<Symbol> GetMembers(BoundWithExpression expression)
    {
        var builder = ImmutableArray.CreateBuilder<Symbol>(expression.Assignments.Length);
        foreach (var assignment in expression.Assignments)
            builder.Add(assignment.Member);

        return builder.DrainToImmutable();
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (Syntax is not WithExpressionSyntax update)
            return _values = [];

        _receiver = SemanticModel.GetOperation(update.Expression);
        var entries = update.Entries;
        var builder = ImmutableArray.CreateBuilder<Operation>(entries.Count);
        foreach (var entry in entries)
        {
            if (entry is WithAssignmentSyntax assignment)
                builder.AddIfNotNull(SemanticModel.GetOperation(assignment.Expression));
        }

        _values = builder.DrainToImmutable();
        return _receiver is null ? _values : _values.Insert(0, _receiver);
    }
}

internal sealed class AssignmentOperationImplementation(
    SemanticModel semanticModel,
    BoundExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : BinaryOperandsOperationBase(semanticModel, OperationKind.Assignment, syntax, bound.Type, isImplicit), AssignmentOperation
{
    public Operation? Target => Left;

    public Operation? Value => Right;

    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax switch
        {
            AssignmentExpressionSyntax expression => BindOperands(expression.Left, expression.Right),
            AssignmentStatementSyntax statement => BindOperands(statement.Left, statement.Right),
            _ => []
        };
}
