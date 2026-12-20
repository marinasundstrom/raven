using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly record struct LinearBodyPreparation(BoundBlockStatement? BeforeBase, BoundBlockStatement? Body)
{
    internal static LinearBodyPreparation Create<TSource>(TSource provider, MethodSymbol source, SyntaxNode syntax,
        BoundBlockStatement? prepared, BoundFunctionExpression? function, EmissionCapabilities? capabilities)
        where TSource : LinearBodySource
    {
        var body = prepared ?? Resolve(provider, source, syntax, function);
        if (body is null)
            return default;

        BoundBlockStatement? beforeBase = null;
        if (source.MethodKind == MethodKind.Constructor)
        {
            var initialization = LinearBodyInitialization.Create(source, syntax, provider.UnitType,
                capabilities?.RequiresBaseBeforeFieldStores == true);
            if (initialization.BeforeBase is { } before)
                beforeBase = Lowerer.LowerBlock(source, before);
            if (initialization.AfterBase is { } after)
                body = new BoundBlockStatement([Lowerer.LowerBlock(source, after), body]);
        }

        if (capabilities is { AllowsArrays: true } or { AllowsRangeEnumeration: true })
        {
            body = Lowerer.LowerPortableLoops(source, body, capabilities.AllowsArrays, capabilities.AllowsRangeEnumeration);
            if (beforeBase is not null)
                beforeBase = Lowerer.LowerPortableLoops(source, beforeBase, capabilities.AllowsArrays, capabilities.AllowsRangeEnumeration);
        }
        return new(beforeBase, body);
    }

    private static BoundBlockStatement? Resolve<TSource>(TSource provider, MethodSymbol source, SyntaxNode syntax,
        BoundFunctionExpression? function)
        where TSource : LinearBodySource
    {
        if (function is not null)
            return LinearBodyFrame.FunctionBlock(function);
        if (LinearBodyInitialization.IsDeclarationConstructor(source, syntax))
            return new BoundBlockStatement([]);
        if (provider.SynthesizedBody(source) is { } synthesized)
            return synthesized;

        // Arrow clauses and extension accessors must lower in the callable's generic scope.
        if (syntax is ArrowExpressionClauseSyntax)
            return provider.Block(syntax, BoundTreeView.Original) is { } arrow ? Lowerer.LowerBlock(source, arrow) : null;
        if (source.AssociatedSymbol is PropertySymbol { IsExtensionProperty: true } &&
            provider.Block(syntax, BoundTreeView.Original) is { } extension)
            return Lowerer.LowerBlock(source, extension);
        return provider.Block(syntax, BoundTreeView.Lowered);
    }
}
