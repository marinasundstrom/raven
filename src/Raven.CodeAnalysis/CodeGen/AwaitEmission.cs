using System;
using System.Collections.Generic;
using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.CodeGen;

internal static class AwaitEmission
{
    private const string HelperName = "System.Runtime.CompilerServices.AsyncHelpers";
    internal static readonly Type? RuntimeHelpersType =
        typeof(AsyncTaskMethodBuilder).Assembly.GetType(HelperName, throwOnError: false)
        ?? Type.GetType(HelperName + ", System.Private.CoreLib", throwOnError: false);

    // Keep only open runtime methods here. Closed methods may reference a generated type.
    private static readonly Dictionary<string, MethodInfo> Helpers = FindHelpers();

    private static Dictionary<string, MethodInfo> FindHelpers()
    {
        var helpers = new Dictionary<string, MethodInfo>(StringComparer.Ordinal);
        if (RuntimeHelpersType is not { } runtime)
            return helpers;

        foreach (var method in runtime.GetMethods(BindingFlags.Public | BindingFlags.Static))
        {
            if (method.Name != "Await" || method.GetParameters() is not [{ ParameterType: var parameter }])
                continue;

            if (method.IsGenericMethodDefinition)
            {
                if (!parameter.IsGenericType || method.GetGenericArguments().Length != 1)
                    continue;
                parameter = parameter.GetGenericTypeDefinition();
            }

            if (parameter.FullName is { } name)
                helpers.TryAdd(name, method);
        }
        return helpers;
    }

    internal static void Emit(ExpressionGenerator host, BoundAwaitExpression node, bool preserveResult)
    {
        // The target contract has already checked AsyncHelpers in the reference assemblies.
        if (!host.Compilation.IsRuntimeAsyncEnabled ||
            DotNetRuntimeAsync.DirectAwaitParameter(node.Expression.Type) is not { } name ||
            !Helpers.TryGetValue(name, out var helper))
        {
            EmitPattern(host, node);
            return;
        }

        // Nullable<T> is part of the task payload and must survive generic construction.
        if (helper.IsGenericMethodDefinition)
            helper = helper.MakeGenericMethod(host.ResolveClrType(node.ResultType));

        host.EmitExpression(node.Expression);
        host.ILGenerator.Emit(OpCodes.Call, helper);
        if (helper.ReturnType != typeof(void))
        {
            if (!preserveResult)
                host.ILGenerator.Emit(OpCodes.Pop);
        }
        else if (preserveResult && (node.ResultType.SpecialType == SpecialType.System_Unit ||
            node.GetResultMethod.ReturnType.SpecialType == SpecialType.System_Unit))
        {
            host.EmitUnitValue();
        }
    }

    private static void EmitPattern(ExpressionGenerator host, BoundAwaitExpression node)
    {
        var il = host.ILGenerator;
        var getAwaiter = node.GetAwaiterMethod;
        var byAddress = !getAwaiter.IsStatic && node.Expression.Type is { IsValueType: true };
        host.EmitExpression(node.Expression, emitAddress: byAddress);
        il.Emit(getAwaiter.IsStatic || byAddress ? OpCodes.Call : OpCodes.Callvirt, host.GetMethodInfo(getAwaiter));

        var getResult = node.GetResultMethod;
        if (!getResult.IsStatic && node.AwaiterType.IsValueType)
        {
            var awaiter = il.DeclareLocal(host.ResolveClrType(node.AwaiterType));
            il.Emit(OpCodes.Stloc, awaiter);
            il.Emit(OpCodes.Ldloca, awaiter);
        }
        il.Emit(getResult.IsStatic || node.AwaiterType.IsValueType ? OpCodes.Call : OpCodes.Callvirt, host.GetMethodInfo(getResult));
    }
}
