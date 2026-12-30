using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct AsyncMethodAnalysis(bool RequiresStateMachine, bool ContainsAwait)
{
    internal static AsyncMethodAnalysis Analyze(StateMachineServices services, SourceMethodSymbol method, BoundBlockStatement body)
    {
        ArgumentNullException.ThrowIfNull(method);
        ArgumentNullException.ThrowIfNull(body);
        if (!method.IsAsync)
            return default;

        var awaits = method.ContainsAwait || BoundAwaitAnalysis.ContainsAwait(body) || HasAwaitInDeclaringSyntax(method);
        method.SetContainsAwait(awaits);
        return Create(services, awaits);
    }

    internal static AsyncMethodAnalysis Analyze(StateMachineServices services, SourceLambdaSymbol lambda, BoundBlockStatement body)
    {
        ArgumentNullException.ThrowIfNull(lambda);
        ArgumentNullException.ThrowIfNull(body);
        if (!lambda.IsAsync)
            return default;

        var awaits = BoundAwaitAnalysis.ContainsAwait(body);
        lambda.SetContainsAwait(awaits);
        return Create(services, awaits);
    }

    private static AsyncMethodAnalysis Create(StateMachineServices services, bool awaits) =>
        new((awaits || services.UseHeapAsyncStateMachines) && !services.IsRuntimeAsyncEnabled, awaits);

    private static bool HasAwaitInDeclaringSyntax(SourceMethodSymbol method)
    {
        foreach (var reference in method.DeclaringSyntaxReferences)
        {
            SyntaxNode? body = reference.GetSyntax() switch
            {
                MethodDeclarationSyntax declaration => (SyntaxNode?)declaration.Body ?? declaration.ExpressionBody?.Expression,
                FunctionStatementSyntax function => (SyntaxNode?)function.Body ?? function.ExpressionBody?.Expression,
                _ => null
            };
            if (body is not null && Compilation.ContainsAwaitExpressionOutsideNestedFunctions(body))
                return true;
        }

        return false;
    }
}
