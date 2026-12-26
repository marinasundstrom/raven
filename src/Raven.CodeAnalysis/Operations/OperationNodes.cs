using System.Collections.Immutable;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal abstract class PatternOperationBase(
    SemanticModel semanticModel,
    OperationKind kind,
    SyntaxNode syntax,
    TypeSymbol? type,
    bool isImplicit)
    : OperationBase(semanticModel, kind, syntax, type, isImplicit), PatternOperation;

internal sealed class DiscardPatternOperationImplementation(
    SemanticModel semanticModel,
    BoundDiscardPattern bound,
    SyntaxNode syntax,
    bool isImplicit)
    : PatternOperationBase(semanticModel, OperationKind.DiscardPattern, syntax, bound.Type, isImplicit), DiscardPatternOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal abstract class DesignatorOperationBase(
    SemanticModel semanticModel,
    OperationKind kind,
    SyntaxNode syntax,
    TypeSymbol? type,
    bool isImplicit)
    : OperationBase(semanticModel, kind, syntax, type, isImplicit), DesignatorOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class SingleVariableDesignatorOperationImplementation(
    SemanticModel semanticModel,
    BoundSingleVariableDesignator bound,
    SyntaxNode syntax,
    bool isImplicit)
    : DesignatorOperationBase(semanticModel, OperationKind.SingleVariableDesignator, syntax, bound.Type, isImplicit), SingleVariableDesignatorOperation
{
    public LocalSymbol Local { get; } = bound.Local;
}

internal sealed class DiscardDesignatorOperationImplementation(
    SemanticModel semanticModel,
    BoundDiscardDesignator bound,
    SyntaxNode syntax,
    bool isImplicit)
    : DesignatorOperationBase(semanticModel, OperationKind.DiscardDesignator, syntax, bound.Type, isImplicit), DiscardDesignatorOperation;

internal sealed class EmptyCollectionOperationImplementation : OperationBase, EmptyCollectionOperation
{
    internal EmptyCollectionOperationImplementation(SemanticModel semanticModel, BoundEmptyCollectionExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.EmptyCollection, syntax, bound.Type, isImplicit)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class SelfOperationImplementation : OperationBase, SelfOperation
{
    internal SelfOperationImplementation(SemanticModel semanticModel, BoundSelfExpression bound, SyntaxNode syntax, bool isImplicit)
        : base(semanticModel, OperationKind.SelfReference, syntax, bound.Type, isImplicit)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class UnitOperationImplementation : OperationBase, UnitOperation
{
    internal UnitOperationImplementation(
        SemanticModel semanticModel,
        BoundUnitExpression bound,
        SyntaxNode syntax,
        bool isImplicit)
        : base(semanticModel, OperationKind.Unit, syntax, bound.Type, isImplicit)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class ConditionalAccessInstanceOperationImplementation : OperationBase, ConditionalAccessInstanceOperation
{
    internal ConditionalAccessInstanceOperationImplementation(SemanticModel semanticModel, BoundConditionalReceiverExpression bound, SyntaxNode syntax)
        : base(semanticModel, OperationKind.ConditionalAccessInstance, syntax, bound.Type, isImplicit: true)
    {
    }

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class TypeOperationImplementation(
    SemanticModel semanticModel,
    BoundTypeExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.TypeExpression, syntax, bound.Type, isImplicit), TypeOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class NamespaceOperationImplementation(
    SemanticModel semanticModel,
    BoundNamespaceExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.NamespaceExpression, syntax, bound.Type, isImplicit), NamespaceOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class InvalidOperationImplementation(
    SemanticModel semanticModel,
    BoundErrorExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Invalid, syntax, bound.Type, isImplicit), InvalidOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}
