using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal sealed class BreakOperationImplementation(
    SemanticModel semanticModel,
    BoundBreakStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Break, syntax, null, isImplicit), BreakOperation
{
    public LabelSymbol? TargetLabel { get; } = bound.TargetLabel;

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class BreakExpressionOperationImplementation(
    SemanticModel semanticModel,
    BoundBreakExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.BreakExpression, syntax, bound.Type, isImplicit), BreakOperation
{
    public LabelSymbol? TargetLabel { get; } = bound.TargetLabel;

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class ContinueOperationImplementation(
    SemanticModel semanticModel,
    BoundContinueStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Continue, syntax, null, isImplicit), ContinueOperation
{
    public LabelSymbol? TargetLabel { get; } = bound.TargetLabel;

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class ContinueExpressionOperationImplementation(
    SemanticModel semanticModel,
    BoundContinueExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ContinueExpression, syntax, bound.Type, isImplicit), ContinueOperation
{
    public LabelSymbol? TargetLabel { get; } = bound.TargetLabel;

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class GotoOperationImplementation(
    SemanticModel semanticModel,
    BoundGotoStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Goto, syntax, null, isImplicit), GotoOperation
{
    public LabelSymbol Target { get; } = bound.Target;

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class LabeledOperationImplementation(
    SemanticModel semanticModel,
    BoundLabeledStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Labeled, syntax, null, isImplicit), LabeledOperation
{
    public LabelSymbol Label { get; } = bound.Label;

    protected override ImmutableArray<Operation> GetChildrenCore() => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class ConditionalGotoOperationImplementation(
    SemanticModel semanticModel,
    BoundConditionalGotoStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ConditionalGoto, syntax, null, isImplicit), ConditionalGotoOperation
{
    public LabelSymbol Target => bound.Target;

    public bool JumpIfTrue => bound.JumpIfTrue;

    public Operation? Condition => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => SemanticModel.GetSyntax(bound.Condition) is { } condition
            ? OperationUtilities.OneOrNone(SemanticModel.GetOperation(condition))
            : [];
}
