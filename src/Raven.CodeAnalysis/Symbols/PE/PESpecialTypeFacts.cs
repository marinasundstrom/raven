using System;
using System.Collections.Generic;

namespace Raven.CodeAnalysis.Symbols;

internal static class PESpecialTypeFacts
{
    private static readonly Dictionary<string, SpecialType> s_specialTypeByFullName = new(StringComparer.Ordinal)
    {
        ["System.Object"] = SpecialType.System_Object,
        ["System.Enum"] = SpecialType.System_Enum,
        ["System.MulticastDelegate"] = SpecialType.System_MulticastDelegate,
        ["System.Delegate"] = SpecialType.System_Delegate,
        ["System.ValueType"] = SpecialType.System_ValueType,
        ["System.Void"] = SpecialType.System_Void,
        ["System.Boolean"] = SpecialType.System_Boolean,
        ["System.Char"] = SpecialType.System_Char,
        ["System.SByte"] = SpecialType.System_SByte,
        ["System.Byte"] = SpecialType.System_Byte,
        ["System.Int16"] = SpecialType.System_Int16,
        ["System.UInt16"] = SpecialType.System_UInt16,
        ["System.Int32"] = SpecialType.System_Int32,
        ["System.UInt32"] = SpecialType.System_UInt32,
        ["System.Int64"] = SpecialType.System_Int64,
        ["System.UInt64"] = SpecialType.System_UInt64,
        ["System.Decimal"] = SpecialType.System_Decimal,
        ["System.Single"] = SpecialType.System_Single,
        ["System.Double"] = SpecialType.System_Double,
        ["System.String"] = SpecialType.System_String,
        ["System.IntPtr"] = SpecialType.System_IntPtr,
        ["System.UIntPtr"] = SpecialType.System_UIntPtr,
        ["System.Array"] = SpecialType.System_Array,
        ["System.Collections.IEnumerable"] = SpecialType.System_Collections_IEnumerable,
        ["System.Collections.Generic.IEnumerable`1"] = SpecialType.System_Collections_Generic_IEnumerable_T,
        ["System.Collections.Generic.IList`1"] = SpecialType.System_Collections_Generic_IList_T,
        ["System.Collections.Generic.ICollection`1"] = SpecialType.System_Collections_Generic_ICollection_T,
        ["System.Collections.IEnumerator"] = SpecialType.System_Collections_IEnumerator,
        ["System.Collections.Generic.IEnumerator`1"] = SpecialType.System_Collections_Generic_IEnumerator_T,
        ["System.Nullable`1"] = SpecialType.System_Nullable_T,
        ["System.DateTime"] = SpecialType.System_DateTime,
        ["System.Runtime.CompilerServices.IsVolatile"] = SpecialType.System_Runtime_CompilerServices_IsVolatile,
        ["System.IDisposable"] = SpecialType.System_IDisposable,
        ["System.TypedReference"] = SpecialType.System_TypedReference,
        ["System.ArgIterator"] = SpecialType.System_ArgIterator,
        ["System.RuntimeArgumentHandle"] = SpecialType.System_RuntimeArgumentHandle,
        ["System.RuntimeFieldHandle"] = SpecialType.System_RuntimeFieldHandle,
        ["System.RuntimeMethodHandle"] = SpecialType.System_RuntimeMethodHandle,
        ["System.RuntimeTypeHandle"] = SpecialType.System_RuntimeTypeHandle,
        ["System.IAsyncResult"] = SpecialType.System_IAsyncResult,
        ["System.AsyncCallback"] = SpecialType.System_AsyncCallback,
        ["System.Runtime.CompilerServices.AsyncVoidMethodBuilder"] = SpecialType.System_Runtime_CompilerServices_AsyncVoidMethodBuilder,
        ["System.Runtime.CompilerServices.AsyncTaskMethodBuilder"] = SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder,
        ["System.Runtime.CompilerServices.AsyncTaskMethodBuilder`1"] = SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T,
        ["System.Runtime.CompilerServices.AsyncStateMachineAttribute"] = SpecialType.System_Runtime_CompilerServices_AsyncStateMachineAttribute,
        ["System.Runtime.CompilerServices.IteratorStateMachineAttribute"] = SpecialType.System_Runtime_CompilerServices_IteratorStateMachineAttribute,
        ["System.Threading.Tasks.Task"] = SpecialType.System_Threading_Tasks_Task,
        ["System.Concurrency.Tasks.Task`1"] = SpecialType.System_Threading_Tasks_Task_T,
        ["System.Threading.Tasks.Task`1"] = SpecialType.System_Threading_Tasks_Task_T,
        ["System.Runtime.InteropServices.WindowsRuntime.EventRegistrationToken"] = SpecialType.System_Runtime_InteropServices_WindowsRuntime_EventRegistrationToken,
        ["System.Runtime.InteropServices.WindowsRuntime.EventRegistrationTokenTable`1"] = SpecialType.System_Runtime_InteropServices_WindowsRuntime_EventRegistrationTokenTable_T,
        ["System.ValueTuple`1"] = SpecialType.System_ValueTuple_T1,
        ["System.ValueTuple`2"] = SpecialType.System_ValueTuple_T2,
        ["System.ValueTuple`3"] = SpecialType.System_ValueTuple_T3,
        ["System.ValueTuple`4"] = SpecialType.System_ValueTuple_T4,
        ["System.ValueTuple`5"] = SpecialType.System_ValueTuple_T5,
        ["System.ValueTuple`6"] = SpecialType.System_ValueTuple_T6,
        ["System.ValueTuple`7"] = SpecialType.System_ValueTuple_T7,
        ["System.ValueTuple`8"] = SpecialType.System_ValueTuple_TRest,
        ["System.Type"] = SpecialType.System_Type,
        ["System.Exception"] = SpecialType.System_Exception,
        ["System.Runtime.CompilerServices.IAsyncStateMachine"] = SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine,
    };

    internal static SpecialType Classify(string? metadataName, bool isRuntimeAsyncStateMachine)
    {
        if (isRuntimeAsyncStateMachine)
            return SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine;

        if (metadataName is not null && s_specialTypeByFullName.TryGetValue(metadataName, out var specialType))
            return specialType;

        return SpecialType.None;
    }
}
