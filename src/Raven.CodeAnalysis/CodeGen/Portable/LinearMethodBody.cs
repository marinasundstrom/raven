using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// Build an instruction plan from the compiler-lowered body before touching a backend.
// Unsupported .NET bodies stay on the general generator; native emission reports the
// source-located boundary. Language rewrites remain owned by the existing Lowerer.
internal sealed class LinearMethodBody(
    ImmutableArray<LinearInstruction> instructions,
    ImmutableArray<EmissionType> localTypes,
    int labelCount,
    ImmutableArray<(BoundFunctionExpression Expression, SyntaxNode Syntax)> functions,
    ImmutableArray<MethodSymbol> localFunctions)
{
    internal LinearMethodBody(ImmutableArray<LinearInstruction> instructions, ImmutableArray<EmissionType> localTypes,
        int labelCount, ImmutableArray<(BoundFunctionExpression Expression, SyntaxNode Syntax)> functions)
        : this(instructions, localTypes, labelCount, functions, []) { }

    internal ImmutableArray<MethodSymbol> LocalFunctions { get; } = localFunctions;

    private readonly ImmutableArray<LinearInstruction> _instructions = ReachableInstructions(instructions);

    internal ImmutableArray<(BoundFunctionExpression Expression, SyntaxNode Syntax)> Functions { get; } = functions;

    internal void Emit(ILinearMethodBuilder builder)
    {
        foreach (var type in localTypes)
            builder.DeclareLocal(type);
        for (var i = 0; i < labelCount; i++)
            builder.DefineLabel();
        foreach (var instruction in _instructions)
            builder.Emit(instruction);
    }

    internal static bool HasSupportedSignature(MethodSymbol method)
        => CallableSignature.TryCreate(method, out _);

    internal static bool ReturnsValue(MethodSymbol method)
        => LinearBodyTypes.HasGenericValueReturn(method) || UnitReturn.IsGetter(method) ||
            CallableSignature.TryType(method.ReturnType, true, out var result) && result.Primitive != EmissionPrimitiveType.NoResult;

    // Lowered match/conditional bodies can retain jumps after a terminating arm.
    // Keep label identities stable, but do not emit instructions with no incoming path.
    private static ImmutableArray<LinearInstruction> ReachableInstructions(ImmutableArray<LinearInstruction> instructions)
    {
        if (instructions.IsEmpty) return instructions;
        var labels = new Dictionary<int, int>();
        for (var i = 0; i < instructions.Length; i++)
            if (instructions[i].Kind == LinearInstructionKind.Label) labels.Add(instructions[i].Integer, i);

        var retained = labels.Count;
        var reachable = new bool[instructions.Length];
        var pending = new Stack<int>();
        pending.Push(0);
        while (pending.TryPop(out var index))
        {
            if (index >= instructions.Length || reachable[index]) continue;
            reachable[index] = true;
            var instruction = instructions[index];
            if (instruction.Kind != LinearInstructionKind.Label)
                retained++;
            if (instruction.Kind is LinearInstructionKind.Branch or LinearInstructionKind.BranchTrue or LinearInstructionKind.BranchFalse)
                pending.Push(labels[instruction.Integer]);
            if (instruction.Kind is not (LinearInstructionKind.Branch or LinearInstructionKind.Return or LinearInstructionKind.CompilerFailure))
                pending.Push(index + 1);
        }

        if (retained == instructions.Length)
            return instructions;

        var result = ImmutableArray.CreateBuilder<LinearInstruction>(retained);
        for (var i = 0; i < instructions.Length; i++)
            if (reachable[i] || instructions[i].Kind == LinearInstructionKind.Label)
                result.Add(instructions[i]);
        return result.MoveToImmutable();
    }

    internal static bool TryLower(MethodSymbol source, SemanticModel model, SyntaxNode bodySyntax,
        Func<BoundInvocationExpression, bool> permitsConsoleWrite, out LinearMethodBody? lowered, out LinearBodyFailure? failure,
        EmissionCapabilities? capabilities = null, BoundFunctionExpression? functionBody = null,
        BoundBlockStatement? preparedBody = null, bool forceFunctionInstance = false)
    {
        var session = new LinearBodyLowering(source, model, bodySyntax, permitsConsoleWrite, capabilities, functionBody, forceFunctionInstance);
        return session.TryBuild(preparedBody, out lowered, out failure);
    }
}
