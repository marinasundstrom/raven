using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface AwaitForServices : TypeInferenceMatchingServices
{
    NamedTypeSymbol? CancellationTokenType { get; }
}

internal sealed class AwaitForLowerer(Symbol owner, AwaitForServices services) : AwaitLoopLowering
{
    private int _ordinal;
    private NamedTypeSymbol? _tokenType;
    private bool _tokenResolved;
    private TypeSymbol? _unitType;
    private TypeSymbol? _booleanType;

    internal static BoundBlockStatement Rewrite(AwaitForServices services, Symbol owner, BoundBlockStatement body)
    {
        ArgumentNullException.ThrowIfNull(services);
        ArgumentNullException.ThrowIfNull(owner);
        ArgumentNullException.ThrowIfNull(body);
        return (BoundBlockStatement)new AwaitForLowerer(owner, services).VisitStatement(body)!;
    }

    public override BoundNode VisitBlockStatement(BoundBlockStatement node)
    {
        // Most async blocks have no await-for. Copy only on the first changed statement.
        var items = node.Statements.ToImmutableArray();
        ImmutableArray<BoundStatement>.Builder? changes = null;
        for (var index = 0; index < items.Length; index++)
        {
            var original = items[index];
            var rewritten = VisitStatement(original);
            if (!ReferenceEquals(original, rewritten))
                (changes ??= items.ToBuilder())[index] = rewritten;
        }

        return changes is null ? node
            : new BoundBlockStatement(changes.MoveToImmutable(), node.LocalsToDispose, node.IntroduceILScope);
    }

    public override TypeSymbol UnitType => _unitType ??= services.GetSpecialType(SpecialType.System_Unit);
    public override TypeSymbol BooleanType => _booleanType ??= services.GetSpecialType(SpecialType.System_Boolean);

    public override LocalSymbol Enumerator(TypeSymbol type) => new SourceLocalSymbol(
        $"<asyncEnumerator>__awaitfor_{_ordinal++}", type, true, owner, owner.ContainingType,
        owner.ContainingNamespace, [Location.None], []);

    public override bool IsCancellationToken(ParameterSymbol parameter)
    {
        if (!_tokenResolved)
        {
            _tokenType = services.CancellationTokenType;
            _tokenResolved = true;
        }

        return _tokenType is not null && SymbolEqualityComparer.Default.Equals(parameter.Type, _tokenType);
    }

    public override BoundExpression Await(BoundExpression operand)
    {
        if (!AwaitablePattern.TryFind(operand.Type, null, out var awaitable, out _, out _))
            return operand;

        var result = awaitable.GetResultMethod.ReturnType;
        return new BoundAwaitExpression(operand, result.SpecialType == SpecialType.System_Void ? UnitType : result,
            awaitable.AwaiterType, awaitable.GetAwaiterMethod, awaitable.GetResultMethod, awaitable.IsCompletedProperty);
    }

    public override BoundExpression Convert(BoundExpression value, TypeSymbol type)
    {
        var source = value.Type;
        if (source is null || SymbolEqualityComparer.Default.Equals(source, type))
            return value;
        var conversion = services.ClassifyConversion(source, type, includeUserDefined: true);
        return conversion.Exists ? new BoundConversionExpression(value, type, conversion) : value;
    }
}
