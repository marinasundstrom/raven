using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class AsyncReceiverAnalysis : BoundTreeWalker
{
    private TypeSymbol? _self;
    private NamedTypeSymbol? _frame;

    internal static TypeSymbol? CapturedSelf(MethodSymbol method)
    {
        if (method is SourceLambdaSymbol lambda)
        {
            foreach (var capture in lambda.CapturedVariables)
            {
                if (capture is TypeSymbol type)
                    return type;
            }
        }

        return null;
    }

    internal static TypeSymbol? Resolve(SourceLambdaSymbol lambda, BoundBlockStatement body, TypeSymbol? selfType)
    {
        if (selfType is not null)
            return selfType;

        var hasCaptures = lambda.HasCaptures;
        if (hasCaptures)
        {
            NamedTypeSymbol? fallback = null;
            foreach (var capture in lambda.CapturedVariables)
            {
                if (capture.ContainingType is not { } owner)
                    continue;
                if (capture is FieldSymbol)
                    return owner;
                fallback ??= owner;
            }

            if (fallback is not null)
                return fallback;
        }

        var finder = new AsyncReceiverAnalysis();
        finder.VisitBlockStatement(body);
        return hasCaptures ? finder._self ?? finder._frame : finder._frame;
    }

    public override void VisitSelfExpression(BoundSelfExpression node) => _self ??= node.Type;

    public override void VisitFieldAccess(BoundFieldAccess node)
    {
        if (_frame is null && node.Field.ContainingType is { } owner &&
            owner.Name.StartsWith("<>c__DisplayClass", StringComparison.Ordinal))
            _frame = owner;

        base.VisitFieldAccess(node);
    }

    public override void VisitFunctionExpression(BoundFunctionExpression node) { }
    public override void VisitFunctionStatement(BoundFunctionStatement node) { }
}
