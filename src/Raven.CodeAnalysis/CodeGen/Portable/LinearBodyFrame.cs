using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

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
        var parameters = _source.Parameters;
        // Structural comparison can itself scan both parameter lists for ordinals.
        for (var i = 0; i < parameters.Length; i++)
            if (ReferenceEquals(parameters[i], parameter))
                return IsStatic ? i : i + 1;
        var ordinal = parameters.IndexOf(parameter, SymbolEqualityComparer.Default);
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

    private static bool TryLoadCapture(int index, LinearBodyBuilder builder, SyntaxNode syntax)
    {
        if (index < 0)
            return false;
        builder.Emit(LinearInstructionKind.LoadCapture, syntax, index);
        return true;
    }

    internal bool TryLoadLocal(LocalSymbol local, LinearBodyLocals locals, LinearBodyBuilder builder, SyntaxNode syntax)
    {
        if (TryLoadCapture(CaptureIndex(local), builder, syntax))
            return true;
        if (!locals.TryGetSlot(local, out var slot))
            return false;
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, slot);
        return true;
    }

    internal bool TryLoadParameter(ParameterSymbol parameter, LinearBodyBuilder builder, SyntaxNode syntax)
    {
        if (TryLoadCapture(CaptureIndex(parameter), builder, syntax))
            return true;
        var index = ArgumentIndex(parameter);
        if (index < 0)
            return false;
        builder.Emit(LinearInstructionKind.Argument, syntax, index);
        if (parameter.RefKind is RefKind.Ref or RefKind.Out)
            builder.Add(new(LinearInstructionKind.LoadIndirect, syntax, Type: parameter.Type));
        return true;
    }

    internal bool TryLoadSelf(TypeSymbol type, LinearBodyBuilder builder, SyntaxNode syntax)
    {
        if (TryLoadCapture(ReceiverIndex(type), builder, syntax))
            return true;
        if (IsStatic)
            return false;
        var owner = _source.ContainingType;
        if (!SymbolEqualityComparer.Default.Equals(type, owner) &&
            (owner is not SynthesizedAsyncStateMachineTypeSymbol || type is not NamedTypeSymbol named ||
                !SymbolEqualityComparer.Default.Equals(named.OriginalDefinition, owner)))
            return false;
        builder.Emit(LinearInstructionKind.Receiver, syntax);
        if (type.IsValueType)
            builder.Add(new(LinearInstructionKind.LoadIndirect, syntax, Type: type));
        return true;
    }

    internal bool TryLoadBase(TypeSymbol type, LinearBodyBuilder builder, SyntaxNode syntax)
    {
        if (TryLoadCapture(BaseReceiverIndex(type), builder, syntax))
            return true;
        if (IsStatic || !SymbolEqualityComparer.Default.Equals(type, _source.ContainingType?.BaseType))
            return false;
        builder.Emit(LinearInstructionKind.Receiver, syntax);
        return true;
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
