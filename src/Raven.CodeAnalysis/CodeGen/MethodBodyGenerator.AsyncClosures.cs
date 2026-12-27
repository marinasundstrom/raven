using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal partial class MethodBodyGenerator
{
    private BoundBlockStatement PrepareAsyncMethodClosure(
        SynthesizedAsyncStateMachineTypeSymbol stateMachine,
        BoundBlockStatement body)
    {
        return MethodLocalEmission.PrepareStateMachine(this, stateMachine.AsyncMethod, stateMachine.OriginalBody, body, captured => captured switch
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
        return MethodLocalEmission.PrepareStateMachine(this, stateMachine.IteratorMethod, stateMachine.OriginalBody, body, captured => captured switch
        {
            LocalSymbol local when stateMachine.TryGetHoistedLocalField(local, out var field) => field,
            ParameterSymbol parameter when stateMachine.ParameterFieldMap.TryGetValue(parameter, out var field) => field,
            TypeSymbol => stateMachine.ThisField,
            ParameterSymbol { Name: "self" } => stateMachine.ThisField,
            _ => null
        });
    }
}
