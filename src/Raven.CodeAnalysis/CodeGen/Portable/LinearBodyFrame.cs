using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearBodyFrame
{
    private readonly MethodSymbol _source;
    private readonly ImmutableArray<Symbol> _captures;

    internal bool IsStatic { get; }

    internal LinearBodyFrame(MethodSymbol source, BoundFunctionExpression? function, bool forceInstance)
    {
        _source = source;
        _captures = function?.CapturedVariables.ToImmutableArray() ?? [];
        IsStatic = function is null ? source.IsStatic : _captures.IsEmpty && !forceInstance;
    }

    internal int ArgumentIndex(ParameterSymbol parameter)
    {
        var ordinal = _source.Parameters.IndexOf(parameter, SymbolEqualityComparer.Default);
        return ordinal < 0 || IsStatic ? ordinal : ordinal + 1;
    }

    internal int CaptureIndex(Symbol symbol) => _captures.IndexOf(symbol, SymbolEqualityComparer.Default);

    internal int ReceiverIndex(TypeSymbol? receiver)
    {
        for (var i = 0; i < _captures.Length; i++)
            if (_captures[i] is NamedTypeSymbol owner && SymbolEqualityComparer.Default.Equals(owner, receiver))
                return i;
        return -1;
    }

    internal int BaseReceiverIndex(TypeSymbol? baseType)
    {
        for (var i = 0; i < _captures.Length; i++)
            if (_captures[i] is NamedTypeSymbol owner &&
                SymbolEqualityComparer.Default.Equals(owner, _source.ContainingType) &&
                SymbolEqualityComparer.Default.Equals(owner.BaseType, baseType))
                return i;
        return -1;
    }

    internal static BoundBlockStatement FunctionBlock(BoundFunctionExpression function)
    {
        var returnsUnit = function.ReturnType.SpecialType == SpecialType.System_Unit;
        if (function.Body is BoundBlockExpression block)
        {
            var statements = block.Statements.ToImmutableArray();
            if (!returnsUnit && !statements.IsEmpty && statements[^1] is BoundExpressionStatement last)
                statements = statements.SetItem(statements.Length - 1, new BoundReturnStatement(last.Expression));
            return new BoundBlockStatement(statements, block.LocalsToDispose);
        }

        BoundStatement statement = returnsUnit
            ? new BoundExpressionStatement(function.Body)
            : new BoundReturnStatement(function.Body);
        return new BoundBlockStatement([statement]);
    }
}
