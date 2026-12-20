using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private SyntaxNode GetFunctionExpressionRebindRoot(FunctionExpressionSyntax functionExpression)
    {
        // A transferred span can now identify a different method's statement.
        // Only the function itself or one of its ancestors can be its binding root.
        if (Compilation.TryGetFunctionExpressionRebindRootDescriptor(functionExpression, out var cached) &&
            cached.Span.Contains(functionExpression.Span))
        {
            for (SyntaxNode? node = functionExpression; node is not null; node = node.Parent)
            {
                if (node.Kind == cached.Kind && node.Span == cached.Span)
                    return node;
            }
        }

        var root = FindFunctionExpressionRebindRoot(functionExpression);
        Compilation.StoreFunctionExpressionRebindRootDescriptor(functionExpression,
            new Compilation.FunctionExpressionRebindRootDescriptor(root.Span, root.Kind));
        return root;
    }

    private static SyntaxNode FindFunctionExpressionRebindRoot(FunctionExpressionSyntax functionExpression)
    {
        ExpressionSyntax? enclosingExpression = null;
        for (SyntaxNode child = functionExpression; child.Parent is { } current; child = current)
        {
            if (current is FunctionExpressionSyntax)
                continue;

            // The path to an argument passes through the argument list. A lambda
            // in the receiver does not need the invocation's argument context.
            if (current is InvocationExpressionSyntax invocation && IsSameSyntaxNode(child, invocation.ArgumentList))
                return GetInvocationArgumentFunctionExpressionRebindRoot(invocation);

            // Stay inside the executable body of an expression-bodied declaration.
            if (current is FunctionStatementSyntax or BaseMethodDeclarationSyntax)
                break;
            if (current is StatementSyntax statement)
                return statement;
            if (enclosingExpression is null && current is ExpressionSyntax expression)
                enclosingExpression = expression;
        }

        return enclosingExpression ?? functionExpression;
    }

    private static SyntaxNode GetInvocationArgumentFunctionExpressionRebindRoot(InvocationExpressionSyntax invocation)
    {
        if (invocation.Parent is InfixOperatorExpressionSyntax { OperatorToken.Kind: SyntaxKind.PipeToken } pipe &&
            ReferenceEquals(pipe.Right, invocation))
            return pipe;

        var root = invocation;
        while (root.Parent is MemberAccessExpressionSyntax member &&
               IsSameSyntaxNode(member.Expression, root) &&
               member.Parent is InvocationExpressionSyntax chained &&
               IsSameSyntaxNode(chained.Expression, member))
        {
            root = chained;
        }

        for (var current = root.Parent; current is not null; current = current.Parent)
        {
            if (current is FunctionExpressionSyntax or FunctionStatementSyntax or BaseMethodDeclarationSyntax)
                break;
            if (current is StatementSyntax statement)
                return statement;
        }

        return root;
    }

    private static bool IsSameSyntaxNode(SyntaxNode? left, SyntaxNode? right)
    {
        return ReferenceEquals(left, right) ||
               left is not null &&
               right is not null &&
               left.Kind == right.Kind &&
               left.Span == right.Span &&
               ReferenceEquals(left.SyntaxTree, right.SyntaxTree);
    }

    private static bool TryGetEnclosingFunctionExpression(SyntaxNode node, [NotNullWhen(true)] out FunctionExpressionSyntax? enclosingFunctionExpression)
    {
        for (var current = node.Parent; current is not null; current = current.Parent)
        {
            if (current is not FunctionExpressionSyntax functionExpression)
                continue;

            var body = (SyntaxNode?)functionExpression.Body ?? functionExpression.ExpressionBody;
            if (body is not null && body.Span.Contains(node.Span))
            {
                enclosingFunctionExpression = functionExpression;
                return true;
            }
        }

        enclosingFunctionExpression = null;
        return false;
    }

    internal Compilation.FunctionExpressionRebindRootDescriptor GetFunctionExpressionRebindRootDescriptorForTesting(
        FunctionExpressionSyntax functionExpression)
    {
        var root = GetFunctionExpressionRebindRoot(functionExpression);
        return new Compilation.FunctionExpressionRebindRootDescriptor(root.Span, root.Kind);
    }
}
