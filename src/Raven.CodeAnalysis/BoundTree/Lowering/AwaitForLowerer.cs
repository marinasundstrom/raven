using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class AwaitForLowerer(Symbol owner, Compilation compilation) : AwaitLoopLoweringServices
{
    private int _ordinal;

    public static BoundBlockStatement Rewrite(Symbol symbol, BoundBlockStatement body)
    {
        if (symbol is null)
            throw new ArgumentNullException(nameof(symbol));
        if (body is null)
            throw new ArgumentNullException(nameof(body));
        if (symbol.ContainingAssembly is not SourceAssemblySymbol source)
            throw new InvalidOperationException("Await-for lowering requires a source assembly containing symbol.");

        var services = new AwaitForLowerer(symbol, source.Compilation);
        return (BoundBlockStatement)new AwaitLoopLowering(services).VisitStatement(body)!;
    }

    public TypeSymbol UnitType { get; } = compilation.GetSpecialType(SpecialType.System_Unit);
    public TypeSymbol BooleanType => compilation.GetSpecialType(SpecialType.System_Boolean);

    public LocalSymbol Enumerator(TypeSymbol type) => new SourceLocalSymbol(
        $"<asyncEnumerator>__awaitfor_{_ordinal++}", type, true, owner, owner.ContainingType,
        owner.ContainingNamespace, [Location.None], []);

    public bool IsCancellationToken(ParameterSymbol parameter) =>
        AsyncIteratorCancellationUtilities.IsCancellationTokenParameter(compilation, parameter);

    public BoundExpression Await(BoundExpression operand)
    {
        if (!AwaitablePattern.TryFind(operand.Type ?? compilation.ErrorTypeSymbol, null, out var awaitable, out _, out _))
            return operand;

        var result = awaitable.GetResultMethod.ReturnType;
        return new BoundAwaitExpression(operand, result.SpecialType == SpecialType.System_Void ? UnitType : result,
            awaitable.AwaiterType, awaitable.GetAwaiterMethod, awaitable.GetResultMethod, awaitable.IsCompletedProperty);
    }

    public BoundExpression Convert(BoundExpression value, TypeSymbol type)
    {
        if (SymbolEqualityComparer.Default.Equals(value.Type, type))
            return value;
        var conversion = compilation.ClassifyConversion(value.Type, type);
        return conversion.Exists ? new BoundConversionExpression(value, type, conversion) : value;
    }
}
