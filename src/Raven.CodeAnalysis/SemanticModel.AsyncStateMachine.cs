using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal void EnsureAsyncLoweredForDeclaredMethod(MethodDeclarationSyntax methodDeclaration, MethodSymbol methodSymbol)
    {
        if (methodSymbol is not SourceMethodSymbol original ||
            original.IsSignatureSkeleton || original.AsyncStateMachine is not null)
            return;

        var block = methodDeclaration.Body;
        var body = (SyntaxNode?)block ?? methodDeclaration.ExpressionBody?.Expression;
        var methodKey = GetSyntaxNodeMapKey(methodDeclaration);
        if (!_asyncLoweringInProgress.TryAdd(methodKey, 0))
            return;

        try
        {
            var sourceMethod = original;
            if (!sourceMethod.IsAsync &&
                methodDeclaration.Modifiers.Any(modifier => modifier.Kind == SyntaxKind.AsyncKeyword) &&
                sourceMethod.ContainingType is NamedTypeSymbol containingType)
            {
                foreach (var member in containingType.GetMembers(sourceMethod.Name))
                {
                    if (member is SourceMethodSymbol { IsAsync: true } candidate &&
                        StateMachineIdentity.Matches(candidate, sourceMethod))
                    {
                        sourceMethod = candidate;
                        break;
                    }
                }
            }

            if (body is not null)
            {
                if (Compilation.ContainsAwaitExpressionOutsideNestedFunctions(body))
                    sourceMethod.SetContainsAwait(true);

                _ = GetBoundNode(body, BoundTreeView.Lowered);
                if (sourceMethod.AsyncStateMachine is null &&
                    GetBinder(body).ContainingSymbol is SourceMethodSymbol lowered &&
                    lowered.AsyncStateMachine is { } machine &&
                    StateMachineIdentity.Matches(machine.AsyncMethod, sourceMethod))
                {
                    sourceMethod.SetAsyncStateMachine(machine);
                }

                if (sourceMethod.AsyncStateMachine is null)
                {
                    var bound = GetBoundNode(body, BoundTreeView.Original);
                    var originalBody = bound as BoundBlockStatement;
                    if (block is not null)
                    {
                        if (block.Statements.Count > 0 && (originalBody is null || !originalBody.Statements.Any()))
                            originalBody = TryForceBindMethodBody(methodDeclaration, sourceMethod) ?? originalBody;
                    }
                    else if (bound is BoundExpression expression)
                    {
                        originalBody = ConvertExpressionBodyToBlock(sourceMethod, expression);
                    }

                    if (originalBody is not null && AsyncLowerer.ShouldRewrite(sourceMethod, originalBody))
                        _ = AsyncLowerer.Rewrite(sourceMethod, originalBody);
                }
            }

            if (sourceMethod.AsyncStateMachine is null &&
                sourceMethod.ContainingAssembly is SourceAssemblySymbol { Services: Compilation owner })
            {
                foreach (var candidate in owner.GetSynthesizedAsyncStateMachineTypes())
                {
                    if (StateMachineIdentity.Matches(candidate.AsyncMethod, sourceMethod))
                    {
                        sourceMethod.SetAsyncStateMachine(candidate);
                        break;
                    }
                }
            }

            if (!ReferenceEquals(original, sourceMethod) && original.AsyncStateMachine is null &&
                sourceMethod.AsyncStateMachine is { } resolved)
            {
                original.SetAsyncStateMachine(resolved);
            }
        }
        finally
        {
            _asyncLoweringInProgress.TryRemove(methodKey, out _);
        }
    }

    private BoundBlockStatement? TryForceBindMethodBody(MethodDeclarationSyntax methodDeclaration, SourceMethodSymbol sourceMethod)
    {
        if (methodDeclaration.Body is not { } body || methodDeclaration.Parent is not { } parent)
            return null;

        var methodBinder = new MethodBinder(sourceMethod, GetBinder(parent));
        CacheBinder(methodDeclaration, methodBinder);

        var methodBodyBinder = new MethodBodyBinder(sourceMethod, methodBinder);
        CacheBinder(body, methodBodyBinder);

        return methodBodyBinder.GetOrBind(body) as BoundBlockStatement;
    }
}
