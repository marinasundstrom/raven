using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal sealed class LiteralOperationImplementation(
    SemanticModel semanticModel,
    BoundLiteralExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Literal, syntax, bound.Type, isImplicit), LiteralOperation
{
    public object? Value { get; } = bound.Value;

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class DefaultValueOperationImplementation(
    SemanticModel semanticModel,
    BoundDefaultValueExpression bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.DefaultValue, syntax, bound.Type, isImplicit), DefaultValueOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class InterpolatedStringOperationImplementation(
    SemanticModel semanticModel,
    BoundExpression bound,
    InterpolatedStringExpressionSyntax syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.InterpolatedString, syntax, bound.Type, isImplicit), InterpolatedStringOperation
{
    public ImmutableArray<InterpolatedStringContentOperation> Contents =>
        ChildOperations.As<InterpolatedStringContentOperation>();

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var parts = ((InterpolatedStringExpressionSyntax)Syntax).Contents;
        var builder = ImmutableArray.CreateBuilder<InterpolatedStringContentOperation>(parts.Count);
        foreach (var part in parts)
        {
            if (SemanticModel.GetOperation(part) is InterpolatedStringContentOperation content)
                builder.Add(content);
        }

        return ImmutableArray<Operation>.CastUp<InterpolatedStringContentOperation>(builder.DrainToImmutable());
    }
}

internal sealed class InterpolatedStringTextOperationImplementation(
    SemanticModel semanticModel,
    InterpolatedStringTextSyntax syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.InterpolatedStringText, syntax, semanticModel.Compilation.GetSpecialType(SpecialType.System_String), isImplicit), InterpolatedStringTextOperation
{
    public string Text => ((InterpolatedStringTextSyntax)Syntax).Token.ValueText;

    protected override ImmutableArray<Operation> GetChildrenCore() => ImmutableArray<Operation>.Empty;
}

internal sealed class InterpolationOperationImplementation(
    SemanticModel semanticModel,
    InterpolationSyntax syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Interpolation, syntax, semanticModel.GetBoundNode(syntax.Expression).Type, isImplicit), InterpolationOperation
{
    private Operation? _expression;
    private Operation? _alignmentExpression;

    private InterpolationSyntax Hole => (InterpolationSyntax)Syntax;

    public int? Alignment => Hole.AlignmentExpression is { } width
        ? SemanticModel.GetConstantValue(width).Value as int? : null;

    public string? Format => Hole.FormatClauseToken.Text is [':', ..] clause ? clause[1..] : null;

    public Operation? Expression
    {
        get
        {
            _ = ChildOperations;
            return _expression;
        }
    }

    public Operation? AlignmentExpression
    {
        get
        {
            _ = ChildOperations;
            return _alignmentExpression;
        }
    }

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var hole = Hole;
        _expression = SemanticModel.GetOperation(hole.Expression);
        _alignmentExpression = hole.AlignmentExpression is { } width ? SemanticModel.GetOperation(width) : null;
        if (_expression is null)
            return OperationUtilities.OneOrNone(_alignmentExpression);

        return _alignmentExpression is null ? [_expression] : [_expression, _alignmentExpression];
    }
}
