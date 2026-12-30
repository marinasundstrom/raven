using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface IteratorLoweringServices : IteratorBodyServices
{
    AsyncReturnTypeServices ReturnTypes { get; }
    SynthesizedIteratorTypeSymbol CreateIterator(MethodSymbol method, IteratorSignature signature, TypeSymbol? selfType);
}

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

        return Rewrite(GetServices(method), method, block);
    }

    internal static BoundBlockStatement Rewrite(IteratorLoweringServices services, SourceMethodSymbol method, BoundBlockStatement block)
    {
        var signature = IteratorAnalysis.Classify(services.ReturnTypes, method.ReturnType);
        if (signature.Kind == IteratorMethodKind.None)
            return block;

        method.MarkIterator(signature.Kind, signature.ElementType);
        var machine = method.IteratorStateMachine;
        if (machine is null)
        {
            machine = services.CreateIterator(method, signature, null);
            method.SetIteratorStateMachine(machine);
        }

        return RewriteBody(services, method, machine, block);
    }

    public static BoundBlockStatement Rewrite(SourceLambdaSymbol lambda, BoundBlockStatement block, TypeSymbol? selfType = null)
    {
        if (lambda is null)
            throw new ArgumentNullException(nameof(lambda));
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        return Rewrite(GetServices(lambda), lambda, block, selfType);
    }

    internal static BoundBlockStatement Rewrite(IteratorLoweringServices services, SourceLambdaSymbol lambda,
        BoundBlockStatement block, TypeSymbol? selfType = null)
    {
        var signature = IteratorAnalysis.Classify(services.ReturnTypes, lambda.ReturnType);
        if (signature.Kind == IteratorMethodKind.None)
            return block;

        lambda.MarkIterator(signature.Kind, signature.ElementType);
        var machine = lambda.IteratorStateMachine;
        if (machine is null || (selfType is not null && machine.ThisField is { } receiver &&
            !SymbolEqualityComparer.Default.Equals(receiver.Type, selfType)))
        {
            machine = services.CreateIterator(lambda, signature, selfType);
            lambda.SetIteratorStateMachine(machine);
        }

        return RewriteBody(services, lambda, machine, block);
    }

    private static BoundBlockStatement RewriteBody(IteratorBodyServices services, MethodSymbol method,
        SynthesizedIteratorTypeSymbol machine, BoundBlockStatement block)
    {
        IteratorBodyLowering.Ensure(services, machine, block);
        return IteratorConstructionLowering.Rewrite(services, method, machine);
    }

    private static IteratorLoweringServices GetServices(MethodSymbol method)
    {
        if (method.ContainingAssembly is SourceAssemblySymbol { Services: IteratorLoweringServices services })
            return services;

        throw new InvalidOperationException("Iterator lowering requires a source assembly method.");
    }
}
