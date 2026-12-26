using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Operations;

internal static class OperationUtilities
{
    public static ImmutableArray<Operation>.Builder AddIfNotNull(this ImmutableArray<Operation>.Builder builder, Operation? operation)
    {
        if (operation is not null)
            builder.Add(operation);

        return builder;
    }

    public static ImmutableArray<Operation> CreateChildOperations(SemanticModel semanticModel, SyntaxNode syntax)
        => CreateChildOperations(semanticModel, syntax.ChildNodes());

    public static ImmutableArray<Operation> CreateChildOperations(SemanticModel semanticModel, IEnumerable<SyntaxNode?> syntaxNodes)
    {
        var builder = ImmutableArray.CreateBuilder<Operation>();
        foreach (var child in syntaxNodes)
        {
            if (child is not null)
                builder.AddIfNotNull(semanticModel.GetOperation(child));
        }

        return builder.DrainToImmutable();
    }

    public static Operation? CreateOperationFromBound(SemanticModel semanticModel, BoundNode? boundNode, SyntaxNode fallbackSyntax)
        => boundNode is null ? null : OperationFactory.Create(semanticModel, semanticModel.GetSyntax(boundNode) ?? fallbackSyntax, boundNode);

    internal static Operation? FirstChild(ImmutableArray<Operation> children)
        => children.IsEmpty ? null : children[0];

    internal static ImmutableArray<Operation> OneOrNone(Operation? operation)
        => operation is null ? [] : [operation];

    internal static ImmutableArray<Operation> ExpressionChild(SemanticModel model, ExpressionSyntax? expression)
        => expression is null ? [] : OneOrNone(model.GetOperation(expression));
}

internal sealed class BlockOperationImplementation(
    SemanticModel semanticModel,
    OperationKind kind,
    SyntaxNode syntax,
    ImmutableArray<LocalSymbol> locals,
    TypeSymbol? type,
    bool isImplicit)
    : OperationBase(semanticModel, kind, syntax, type, isImplicit), BlockOperation
{
    public ImmutableArray<Operation> Operations => ChildOperations;

    public ImmutableArray<LocalSymbol> Locals { get; } = locals.IsDefault ? [] : locals;

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class FunctionOperationImplementation(
    SemanticModel semanticModel,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.Function, syntax, null, isImplicit), FunctionOperation
{
    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.CreateChildOperations(SemanticModel, Syntax);
}

internal sealed class ExpressionStatementOperationImplementation(
    SemanticModel semanticModel,
    BoundExpressionStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.ExpressionStatement, syntax, bound.Expression.Type, isImplicit), ExpressionStatementOperation
{
    public Operation? Operation => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.OneOrNone(OperationUtilities.CreateOperationFromBound(
            SemanticModel, bound.Expression, Syntax is ExpressionStatementSyntax statement ? statement.Expression : Syntax));
}

internal sealed class VariableDeclarationOperationImplementation(
    SemanticModel semanticModel,
    BoundLocalDeclarationStatement bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.LocalDeclaration, syntax, null, isImplicit), VariableDeclarationOperation
{
    public ImmutableArray<VariableDeclaratorOperation> Declarators => ChildOperations.As<VariableDeclaratorOperation>();

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        var builder = ImmutableArray.CreateBuilder<VariableDeclaratorOperation>();
        var declaration = Syntax switch
        {
            LocalDeclarationStatementSyntax local => local.Declaration,
            UseDeclarationStatementSyntax use => use.Declaration,
            _ => null
        };
        var fallback = declaration?.Declarators ?? default;
        var index = 0;
        foreach (var declarator in bound.Declarators)
        {
            var operation = SemanticModel.GetSyntax(declarator) is { } mapped
                ? SemanticModel.GetOperation(mapped)
                : OperationFactory.Create(SemanticModel, index < fallback.Count ? fallback[index] : Syntax, declarator);
            if (operation is VariableDeclaratorOperation child)
                builder.Add(child);

            index++;
        }

        return ImmutableArray<Operation>.CastUp<VariableDeclaratorOperation>(builder.DrainToImmutable());
    }
}

internal sealed class VariableDeclaratorOperationImplementation(
    SemanticModel semanticModel,
    BoundVariableDeclarator bound,
    SyntaxNode syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.VariableDeclarator, syntax, bound.Type, isImplicit), VariableDeclaratorOperation
{
    public LocalSymbol Symbol => bound.Local;

    public ImmutableArray<Operation> IgnoredArguments => ImmutableArray<Operation>.Empty;

    public VariableInitializerOperation? Initializer => OperationUtilities.FirstChild(ChildOperations) as VariableInitializerOperation;

    protected override ImmutableArray<Operation> GetChildrenCore()
    {
        if (bound.Initializer is not { } expression || Syntax is not VariableDeclaratorSyntax { Initializer: { } initializer })
            return [];

        return [new VariableInitializerOperationImplementation(
            SemanticModel, expression, initializer, expression.Reason != BoundExpressionReason.None)];
    }
}

internal sealed class VariableInitializerOperationImplementation(
    SemanticModel semanticModel,
    BoundExpression bound,
    EqualsValueClauseSyntax syntax,
    bool isImplicit)
    : OperationBase(semanticModel, OperationKind.VariableDeclarator, syntax, bound.Type, isImplicit), VariableInitializerOperation
{
    public Operation? Value => OperationUtilities.FirstChild(ChildOperations);

    protected override ImmutableArray<Operation> GetChildrenCore()
        => OperationUtilities.ExpressionChild(SemanticModel, ((EqualsValueClauseSyntax)Syntax).Value);
}
