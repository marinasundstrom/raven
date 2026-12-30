using System.Collections.Concurrent;
using System.Threading;

using Raven.CodeAnalysis.Operations;

namespace Raven.CodeAnalysis;

internal interface OperationQueryServices
{
    void EnsureBindingReady();
    BoundNode? Lookup(SyntaxNode node);
    void BindOwner(SyntaxNode owner);
    BoundNode? Bind(SyntaxNode node);
    Operation? Create(SyntaxNode node, BoundNode bound);
}

public partial class SemanticModel
{
    private readonly ConcurrentDictionary<SyntaxNode, Operation> _operationCache = new();

    /// <summary>
    /// Gets the semantic operation corresponding to the specified syntax node.
    /// </summary>
    public Operation? GetOperation(SyntaxNode node, CancellationToken cancellationToken = default)
    {
        ValidateSyntaxNode(node, nameof(node));

        using var semanticAccess = EnterSemanticAccess(cancellationToken);
        using var semanticQueryBinding = EnterSemanticQueryBinding();

        cancellationToken.ThrowIfCancellationRequested();

        return GetOperationCore(node, new ModelOperationQuery(this));
    }

    internal Operation? GetOperationCore<TServices>(SyntaxNode node, TServices services)
        where TServices : OperationQueryServices
    {
        if (_operationCache.TryGetValue(node, out var cached))
            return cached;

        services.EnsureBindingReady();
        var bound = services.Lookup(node);
        if (bound is null && node is PatternSyntax pattern)
        {
            if (FindPatternOwner(pattern) is { } owner)
                services.BindOwner(owner);

            bound = services.Lookup(pattern);
        }

        if (bound is null)
        {
            SyntaxNode? target = node switch
            {
                ExpressionSyntax or StatementSyntax => node,
                ArgumentSyntax argument => argument.Expression,
                InterpolatedStringContentSyntax { Parent: InterpolatedStringExpressionSyntax parent } => parent,
                _ => null
            };
            if (target is not null)
                bound = services.Bind(target);
        }

        if (bound is null || services.Create(node, bound) is not { } operation)
            return null;

        // A nested query during binding may already have published this node.
        return _operationCache.GetOrAdd(node, operation);
    }

    internal static SyntaxNode? FindPatternOwner(PatternSyntax pattern)
    {
        for (var current = pattern.Parent; current is not null; current = current.Parent)
        {
            if (current is IsPatternExpressionSyntax or IfPatternStatementSyntax or IfPatternExpressionSyntax or
                WhilePatternStatementSyntax or MatchExpressionSyntax or PostfixMatchExpressionSyntax or
                MatchStatementSyntax or ForStatementSyntax or PatternDeclarationAssignmentStatementSyntax or CatchClauseSyntax)
                return current;
        }

        return null;
    }

    private readonly struct ModelOperationQuery(SemanticModel model) : OperationQueryServices
    {
        public void EnsureBindingReady() => model.EnsureBindingReadyForSemanticQuery();

        public BoundNode? Lookup(SyntaxNode node) => model.TryGetCachedBoundNode(node);

        public void BindOwner(SyntaxNode owner) => _ = model.GetBoundNode(owner);

        public BoundNode? Bind(SyntaxNode node) =>
            model.TryGetBoundNodeForSemanticQuery(node, out var bound) ? bound : null;

        public Operation? Create(SyntaxNode node, BoundNode bound) => OperationFactory.Create(model, node, bound);
    }
}
