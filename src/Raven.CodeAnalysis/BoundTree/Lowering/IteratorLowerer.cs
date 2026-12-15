using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class IteratorLowerer
{
    public static bool ShouldRewrite(SourceMethodSymbol method, BoundBlockStatement block)
    {
        if (method is null)
            throw new ArgumentNullException(nameof(method));
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        return IteratorAnalysis.ContainsYield(block);
    }

    public static bool ShouldRewrite(SourceLambdaSymbol lambda, BoundBlockStatement block)
    {
        if (lambda is null)
            throw new ArgumentNullException(nameof(lambda));
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        return IteratorAnalysis.ContainsYield(block);
    }

    public static BoundBlockStatement Rewrite(SourceMethodSymbol method, BoundBlockStatement block)
    {
        if (method is null)
            throw new ArgumentNullException(nameof(method));
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        var compilation = GetCompilation(method);

        var signature = IteratorAnalysis.Classify(compilation, method.ReturnType);
        if (signature.Kind == IteratorMethodKind.None)
            return block;

        method.MarkIterator(signature.Kind, signature.ElementType);

        if (method.IteratorStateMachine is null)
        {
            var stateMachine = compilation.CreateIteratorStateMachine(method, signature.Kind, signature.ElementType);
            method.SetIteratorStateMachine(stateMachine);
        }

        var iteratorType = method.IteratorStateMachine;
        if (iteratorType is null)
            throw new InvalidOperationException("Iterator state machine not created.");

        IteratorBodyLowering.Ensure(compilation, iteratorType, block);
        return IteratorConstructionLowering.Rewrite(compilation, method, iteratorType);
    }

    public static BoundBlockStatement Rewrite(SourceLambdaSymbol lambda, BoundBlockStatement block, TypeSymbol? selfType = null)
    {
        if (lambda is null)
            throw new ArgumentNullException(nameof(lambda));
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        var compilation = GetCompilation(lambda);

        var signature = IteratorAnalysis.Classify(compilation, lambda.ReturnType);
        if (signature.Kind == IteratorMethodKind.None)
            return block;

        lambda.MarkIterator(signature.Kind, signature.ElementType);

        if (lambda.IteratorStateMachine is null ||
            (selfType is not null &&
             lambda.IteratorStateMachine.ThisField is { } thisField &&
             !SymbolEqualityComparer.Default.Equals(thisField.Type, selfType)))
        {
            var stateMachine = compilation.CreateIteratorStateMachine(lambda, signature.Kind, signature.ElementType, selfType);
            lambda.SetIteratorStateMachine(stateMachine);
        }

        var iteratorType = lambda.IteratorStateMachine;
        if (iteratorType is null)
            throw new InvalidOperationException("Iterator state machine not created.");

        IteratorBodyLowering.Ensure(compilation, iteratorType, block);
        return IteratorConstructionLowering.Rewrite(compilation, lambda, iteratorType);
    }

    private static Compilation GetCompilation(MethodSymbol method)
    {
        if (method.ContainingAssembly is SourceAssemblySymbol sourceAssembly)
            return sourceAssembly.Compilation;

        throw new InvalidOperationException("Iterator lowering requires a source assembly method.");
    }
}
