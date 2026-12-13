using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class AsyncForLowerer(Symbol owner, Compilation compilation) : AsyncLoopLoweringServices
{
    private int _ordinal;

    internal static BoundBlockStatement Rewrite(Symbol owner, BoundBlockStatement body, bool useExceptionHandling = true)
    {
        var compilation = ((SourceAssemblySymbol)owner.ContainingAssembly).Compilation;
        var services = new AsyncForLowerer(owner, compilation);
        return (BoundBlockStatement)new AsyncLoopLowering(services, compilation, compilation, useExceptionHandling).VisitStatement(body);
    }

    public LocalSymbol Temporary(string name, TypeSymbol type) => new SourceLocalSymbol(
        $"<{name}>__asyncFor{_ordinal++}", type, true, owner, owner.ContainingType,
        owner.ContainingNamespace, [Location.None], []);

    public LabelSymbol Label(string name) => new LabelSymbolImplementation(
        $"{name}__asyncFor{_ordinal++}", owner, owner.ContainingType, owner.ContainingNamespace, [Location.None], []);

    public BoundExpression Convert(BoundExpression value, TypeSymbol type)
        => SymbolEqualityComparer.Default.Equals(value.Type, type) ? value
            : new BoundConversionExpression(value, type, compilation.ClassifyConversion(value.Type, type));
}
