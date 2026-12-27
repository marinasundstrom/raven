using System;
using System.IO;
using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.CompilerServices;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal readonly struct EntryPointEmission(IILBuilder il, IRuntimeSymbolResolver resolver)
{
    private static readonly MethodInfo ConsoleErrorGetter =
        typeof(Console).GetProperty(nameof(Console.Error))?.GetMethod
        ?? throw new InvalidOperationException("System.Console.Error getter was not found.");
    private static readonly MethodInfo TextWriterWriteLineObject =
        typeof(TextWriter).GetMethod(nameof(TextWriter.WriteLine), [typeof(object)])
        ?? throw new InvalidOperationException("System.IO.TextWriter.WriteLine(object) was not found.");

    internal static void Emit(MethodBodyGenerator host, MethodSymbol implementation)
    {
        var emitter = new EntryPointEmission(host.ILGenerator, host.MethodGenerator.TypeGenerator.CodeGen.RuntimeSymbolResolver);
        emitter.EmitBridge(host.Compilation, host.MethodSymbol, implementation);
    }

    private void EmitBridge(Compilation compilation, MethodSymbol bridge, MethodSymbol implementation)
    {
        if (bridge.Parameters.Length == 1)
            il.Emit(OpCodes.Ldarg_0);
        EmitCall(implementation);

        var produced = implementation.ReturnType;
        if (ResolveRuntimeHandler(compilation, produced) is { } handler)
        {
            il.Emit(OpCodes.Call, handler);
            il.Emit(OpCodes.Ret);
            return;
        }

        if (AwaitablePattern.TryFind(produced, null, out var awaitable, out _, out _))
        {
            EmitCall(awaitable.GetAwaiterMethod);
            var awaiter = StoreResult(resolver.GetType(awaitable.AwaiterType, treatUnitAsVoid: true), "awaiter");
            il.Emit(OpCodes.Ldloca, awaiter);
            EmitCall(awaitable.GetResultMethod);
            produced = awaitable.GetResultMethod.ReturnType;
        }

        var exitType = bridge.ReturnType.SpecialType;
        if (produced is NamedTypeSymbol result &&
            EntryPointSignature.TryGetResultPayloadTypes(result, out var ok, out _, out _))
        {
            EmitResult(result, ok.SpecialType == SpecialType.System_Int32, exitType == SpecialType.System_Int32);
            return;
        }

        if (exitType == SpecialType.System_Unit && produced.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit))
            il.Emit(OpCodes.Pop);
        il.Emit(OpCodes.Ret);
    }

    private static MethodInfo? ResolveRuntimeHandler(Compilation compilation, TypeSymbol returnType)
    {
        // The cached target contract checks AsyncHelpers before we consult the host.
        if (!compilation.IsRuntimeAsyncEnabled ||
            !EntryPointSignature.IsRuntimeAsyncEntryPointReturnType(returnType, compilation, out var returnsInt))
            return null;

        const string helperType = "System.Runtime.CompilerServices.AsyncHelpers";
        var runtime = typeof(AsyncTaskMethodBuilder).Assembly.GetType(helperType, throwOnError: false)
            ?? Type.GetType(helperType + ", System.Private.CoreLib", throwOnError: false);
        var parameter = returnsInt ? typeof(Task<int>) : typeof(Task);
        return runtime?.GetMethod("HandleAsyncEntryPoint", 0, BindingFlags.Public | BindingFlags.Static | BindingFlags.ExactBinding,
            null, [parameter], null);
    }

    private void EmitResult(NamedTypeSymbol result, bool useOkValue, bool returnsInt)
    {
        var runtimeType = resolver.GetType(result, treatUnitAsVoid: true);
        var local = StoreResult(runtimeType, "entryResult");
        NamedTypeSymbol? ok = null;
        if (useOkValue)
            result.TryFindUnionCaseType(ResultFacts.OkCaseName, out ok);
        ResultFacts.TryFindFailureCaseType(result, out var failure);

        var okType = ok?.GetNonNullableType();
        var failureType = failure?.GetNonNullableType();
        MethodSymbol? successMethod = null;
        MethodSymbol? failureMethod = null;
        foreach (var member in result.GetMembers("TryGetValue"))
        {
            if (member is not MethodSymbol method || method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;

            var parameters = method.Parameters;
            if (parameters.Length != 1 || parameters[0].RefKind != RefKind.Out)
                continue;

            var element = parameters[0].GetByRefElementType().GetNonNullableType();
            if (successMethod is null && okType is not null && element.MetadataIdentityEquals(okType))
                successMethod = method;
            if (failureMethod is null && failureType is not null && element.MetadataIdentityEquals(failureType))
                failureMethod = method;
        }

        if (successMethod is not null)
            EmitCase(local, runtimeType, successMethod, null, returnsInt);
        if (failureMethod is not null)
            EmitCase(local, runtimeType, failureMethod, failure?.Name ?? ResultFacts.FailureCaseName, returnsInt);

        if (returnsInt)
            il.Emit(OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Ret);
    }

    private void EmitCase(IILocal result, Type runtimeType, MethodSymbol method, string? failureName, bool returnsInt)
    {
        var info = resolver.GetMethodInfo(method);
        var caseType = RuntimeCarrierProjection.TryGetOutLocalElementType(info, runtimeType) ?? typeof(object);
        var storage = il.DeclareLocal(caseType);
        storage.SetLocalSymInfo(failureName is null ? "okCase" : "errorCase");
        var next = il.DefineLabel();
        LoadReceiver(result, runtimeType);
        il.Emit(OpCodes.Ldloca, storage);
        il.Emit(CallOpCode(method, info), info);
        il.Emit(OpCodes.Brfalse, next);

        var getter = ResolveGetter(method.Parameters[0].Type, failureName ?? "Value");
        if (failureName is null)
        {
            if (getter is null)
                throw new InvalidOperationException("Could not resolve case payload getter.");
            LoadReceiver(storage, caseType);
            il.Emit(OpCodes.Call, resolver.GetMethodInfo(getter));
        }
        else
        {
            WriteFailure(storage, caseType, getter);
            if (returnsInt)
                il.Emit(OpCodes.Ldc_I4_1);
        }
        il.Emit(OpCodes.Ret);
        il.MarkLabel(next);
    }

    private void WriteFailure(IILocal storage, Type caseType, MethodSymbol? getter)
    {
        il.Emit(OpCodes.Call, ConsoleErrorGetter);
        if (getter is null)
        {
            il.Emit(OpCodes.Ldloc, storage);
            if (caseType.IsValueType)
                il.Emit(OpCodes.Box, caseType);
        }
        else
        {
            LoadReceiver(storage, caseType);
            il.Emit(OpCodes.Call, resolver.GetMethodInfo(getter));
            if (!getter.ReturnType.IsReferenceType)
                il.Emit(OpCodes.Box, resolver.GetType(getter.ReturnType, treatUnitAsVoid: true));
        }
        il.Emit(OpCodes.Callvirt, TextWriterWriteLineObject);
    }

    private static MethodSymbol? ResolveGetter(TypeSymbol type, string name)
    {
        var normalized = type.GetNonNullableType();
        if (normalized is RefTypeSymbol reference)
            normalized = reference.ElementType;
        if (normalized is not NamedTypeSymbol named)
            return null;

        foreach (var member in named.GetMembers(name))
            if (member is PropertySymbol { GetMethod: { } getter })
                return getter;
        foreach (var member in named.GetMembers())
            if (member is PropertySymbol { GetMethod: { } getter })
                return getter;

        return null;
    }

    private IILocal StoreResult(Type type, string name)
    {
        var local = il.DeclareLocal(type);
        local.SetLocalSymInfo(name);
        il.Emit(OpCodes.Stloc, local);
        return local;
    }

    private void LoadReceiver(IILocal local, Type type)
        => il.Emit(type.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, local);

    private void EmitCall(MethodSymbol method)
    {
        var info = resolver.GetMethodInfo(method);
        il.Emit(CallOpCode(method, info), info);
    }

    private static OpCode CallOpCode(MethodSymbol method, MethodInfo info)
        => method.IsStatic || info.DeclaringType is { IsValueType: true } ? OpCodes.Call : OpCodes.Callvirt;
}
