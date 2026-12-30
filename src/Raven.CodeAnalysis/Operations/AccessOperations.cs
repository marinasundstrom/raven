using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal sealed class DelegateCreationOperationImplementation(
    SemanticModel semanticModel,
    BoundDelegateCreationExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.DelegateCreation, syntax, bound.Type, isImplicit), DelegateCreationOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class AddressOfOperationImplementation(
    SemanticModel semanticModel,
    BoundAddressOfExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.AddressOf, syntax, bound.Type, isImplicit), AddressOfOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class TypeOfOperationImplementation(
    SemanticModel semanticModel,
    BoundTypeOfExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.TypeOf, syntax, bound.Type, isImplicit), TypeOfOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class StackAllocOperationImplementation(
    SemanticModel semanticModel,
    BoundStackAllocExpression bound,
    StackAllocExpressionSyntax syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.StackAlloc, syntax, bound.Type, isImplicit), StackAllocOperation
{
    public TypeSymbol ElementType { get; } = bound.ElementType;

    public Operation Count => ChildOperations[0];

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var count = SemanticModel.GetOperation(((StackAllocExpressionSyntax)Syntax).Count)
            ?? throw new InvalidOperationException("Stack allocation count operation is unavailable.");
        return [count];
    }
}

internal sealed class IndexOperationImplementation(
    SemanticModel semanticModel,
    BoundIndexExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Index, syntax, bound.Type, isImplicit), IndexOperation
{
    public bool IsFromEnd { get; } = bound.IsFromEnd;

    public Operation? Value => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, (Syntax as IndexExpressionSyntax)?.Expression);
}

internal sealed class RangeOperationImplementation(
    SemanticModel semanticModel,
    BoundRangeExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : BinaryOperandsOperationBase(semanticModel, OperationKind.Range, syntax, bound.Type, isImplicit), RangeOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => Syntax is RangeExpressionSyntax range ? BindOperands(range.LeftExpression, range.RightExpression) : [];
}

internal sealed class ElementAccessOperationImplementation(
    SemanticModel semanticModel,
    BoundExpression bound,
    OperationKind kind,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, kind, syntax, bound.Type, isImplicit), ElementAccessOperation
{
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

    public PropertySymbol? Indexer => (bound as BoundIndexerAccessExpression)?.Indexer;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (Syntax is ElementAccessExpressionSyntax access)
        {
            _instance = SemanticModel.GetOperation(access.Expression);
            _arguments = OperationUtilities.CreateChildOperations(SemanticModel, access.ArgumentList.Arguments);
        }
        else
        {
            _arguments = [];
            var receiver = bound switch
            {
                BoundArrayAccessExpression array => array.Receiver,
                BoundIndexerAccessExpression indexer => indexer.Receiver,
                _ => null
            };
            if (receiver is not null && SemanticModel.GetSyntax(receiver) is { } source)
                _instance = SemanticModel.GetOperation(source);
        }

        return _instance is null ? _arguments : _arguments.Insert(0, _instance);
    }
}
