using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal sealed class LinearBodyBuilder(EmissionCapabilities? capabilities)
{
    private readonly ImmutableArray<LinearInstruction>.Builder _instructions = ImmutableArray.CreateBuilder<LinearInstruction>();
    private ImmutableArray<(BoundFunctionExpression, SyntaxNode)>.Builder? _functions;
    private ImmutableArray<MethodSymbol>.Builder? _localFunctions;
    private Dictionary<LabelSymbol, int>? _labels;
    private int _labelCount;

    internal LinearInstructionKind? LastKind => _instructions.Count == 0 ? null : _instructions[^1].Kind;

    internal int DefineLabel() => _labelCount++;

    internal int Label(LabelSymbol symbol)
    {
        var labels = _labels ??= new(SymbolEqualityComparer.Default);
        if (labels.TryGetValue(symbol, out var index))
            return index;
        var created = DefineLabel();
        labels.Add(symbol, created);
        return created;
    }

    internal void Add(LinearInstruction instruction) => _instructions.Add(instruction);

    internal void Emit(LinearInstructionKind kind, SyntaxNode syntax, int integer = 0,
        MethodSymbol? method = null, string? text = null)
    {
        if (kind == LinearInstructionKind.Call && capabilities?.Allows(LinearInstructionKind.ConstrainedCall) == true &&
            method is NativeSelfMethodSymbol { IsStatic: true, ImplementingType: TypeParameterSymbol } nativeMethod)
            Add(new(LinearInstructionKind.ConstrainedCall, syntax,
                Method: nativeMethod.AdapterMethod, Type: nativeMethod.ImplementingType));
        else
            Add(new(kind, syntax, integer, method, text));
    }

    internal void DeclareLocalFunction(MethodSymbol method)
        => (_localFunctions ??= ImmutableArray.CreateBuilder<MethodSymbol>()).Add(method);

    internal void BindFunction(BoundFunctionExpression function, MethodSymbol method, SyntaxNode syntax)
    {
        var functions = _functions ??= ImmutableArray.CreateBuilder<(BoundFunctionExpression, SyntaxNode)>();
        functions.Add((function, syntax));
        Add(new(LinearInstructionKind.FunctionBind, syntax, Method: method, Type: function.DelegateType));
    }

    internal bool TryBuild(LinearBodyLocals locals, [NotNullWhen(true)] out LinearMethodBody? body,
        [NotNullWhen(false)] out LinearBodyFailure? failure)
    {
        // Check the whole plan before pruning unreachable instructions.
        if (capabilities is not null)
        {
            foreach (var instruction in _instructions)
            {
                if (!capabilities.Allows(instruction.Kind))
                {
                    body = null;
                    failure = new("target does not support instruction " + instruction.Kind, instruction.Syntax);
                    return false;
                }
            }
        }

        body = new(_instructions.ToImmutable(), locals.ToImmutable(), _labelCount, _functions?.ToImmutable() ?? [],
            _localFunctions?.ToImmutable() ?? []);
        failure = null;
        return true;
    }
}
