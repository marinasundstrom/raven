using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal partial class MethodBodyGenerator
{
    private BoundBlockStatement PrepareAsyncMethodClosure(
        SynthesizedAsyncStateMachineTypeSymbol stateMachine,
        BoundBlockStatement body)
    {
        return PrepareStateMachineClosure(stateMachine.AsyncMethod, stateMachine.OriginalBody, body, captured => captured switch
        {
            LocalSymbol local when stateMachine.TryGetHoistedLocalField(local, out var field) => field,
            ParameterSymbol parameter when stateMachine.ParameterFieldMap.TryGetValue(parameter, out var field) => field,
            TypeSymbol => stateMachine.ThisField,
            ParameterSymbol { Name: "self" } => stateMachine.ThisField,
            _ => null
        });
    }

    private BoundBlockStatement PrepareIteratorMethodClosure(
        SynthesizedIteratorTypeSymbol stateMachine,
        BoundBlockStatement body)
    {
        return PrepareStateMachineClosure(stateMachine.IteratorMethod, stateMachine.OriginalBody, body, captured => captured switch
        {
            LocalSymbol local when stateMachine.TryGetHoistedLocalField(local, out var field) => field,
            ParameterSymbol parameter when stateMachine.ParameterFieldMap.TryGetValue(parameter, out var field) => field,
            TypeSymbol => stateMachine.ThisField,
            ParameterSymbol { Name: "self" } => stateMachine.ThisField,
            _ => null
        });
    }

    private BoundBlockStatement PrepareStateMachineClosure(
        MethodSymbol method,
        BoundBlockStatement? originalBody,
        BoundBlockStatement body,
        Func<Symbol, FieldSymbol?> getCaptureStorage)
    {
        if (_lambdaClosure is not null || method is not SourceMethodSymbol sourceMethod || originalBody is null)
            return body;

        var captures = new HoistedLocalsCollector(sourceMethod);
        captures.Visit(originalBody);
        if (captures.CapturedSymbols.Count == 0)
            return body;

        var codeGen = MethodGenerator.TypeGenerator.CodeGen;
        var hostGenerator = codeGen.GetOrCreateTypeGenerator(sourceMethod.ContainingType!);
        _hoistedSymbols = captures.CapturedSymbols;
        _outerMethodClosure = hostGenerator.EnsureSharedMethodClosure(
            sourceMethod, captures.CapturedSymbols.ToImmutableArray(),
            captures.LambdaSymbols, captures.LocalFunctionSymbols);

        var closureType = _outerMethodClosure.GetRuntimeType(codeGen);
        _outerMethodClosureLocal = ILGenerator.DeclareLocal(closureType);
        return StateMachineClosure.Emit(this, _outerMethodClosure, closureType, _outerMethodClosureLocal,
            captures.CapturedSymbols, body, getCaptureStorage);
    }
}
