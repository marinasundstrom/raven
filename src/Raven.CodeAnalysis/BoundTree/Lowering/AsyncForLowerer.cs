using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class AsyncForLowerer(Symbol owner, BinaryOperatorServices operators) : AsyncLoopLoweringServices
{
    private int _ordinal;

    internal static BoundBlockStatement Rewrite(Symbol owner, BoundBlockStatement body, BinaryOperatorServices operators,
        UseLoweringServices disposal, bool useExceptionHandling)
    {
        var services = new AsyncForLowerer(owner, operators);
        return (BoundBlockStatement)new AsyncLoopLowering(services, operators, disposal, useExceptionHandling).VisitStatement(body);
    }

    public LocalSymbol Temporary(string name, TypeSymbol type) => new SourceLocalSymbol(
        $"<{name}>__asyncFor{_ordinal++}", type, true, owner, owner.ContainingType,
        owner.ContainingNamespace, [Location.None], []);

    public LabelSymbol Label(string name) => new LabelSymbolImplementation(
        $"{name}__asyncFor{_ordinal++}", owner, owner.ContainingType, owner.ContainingNamespace, [Location.None], []);

    public BoundExpression Convert(BoundExpression value, TypeSymbol type)
        => SymbolEqualityComparer.Default.Equals(value.Type, type) ? value
            : new BoundConversionExpression(value, type, operators.ClassifyConversion(value.Type!, type, includeUserDefined: true));
}
