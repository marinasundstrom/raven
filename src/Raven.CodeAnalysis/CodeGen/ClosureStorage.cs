using System;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

// A null owner means the field lives directly on the state machine.
internal readonly record struct CapturedField(FieldInfo Field, TypeGenerator.LambdaClosure? Owner);

internal static class ClosureStorage
{
    internal static SourceFieldSymbol? GetStorage(NamedTypeSymbol machine, Symbol symbol)
        => machine switch
        {
            SynthesizedAsyncStateMachineTypeSymbol asyncMachine =>
                symbol is LocalSymbol local && asyncMachine.TryGetHoistedLocalField(local, out var field)
                    ? field : GetInput(symbol, asyncMachine.ParameterFieldMap, asyncMachine.ThisField),
            SynthesizedIteratorTypeSymbol iterator =>
                symbol is LocalSymbol local && iterator.TryGetHoistedLocalField(local, out var field)
                    ? field : GetInput(symbol, iterator.ParameterFieldMap, iterator.ThisField),
            _ => null
        };

    private static SourceFieldSymbol? GetInput(Symbol symbol,
        ImmutableDictionary<ParameterSymbol, SourceFieldSymbol> parameters, SourceFieldSymbol? receiver)
        => symbol switch
        {
            ParameterSymbol parameter when parameters.TryGetValue(parameter, out var field) => field,
            TypeSymbol or ParameterSymbol { Name: "self" } => receiver,
            _ => null
        };

    internal static CapturedField? Find(MethodBodyGenerator host, Symbol symbol)
    {
        if (host.OuterMethodClosure is { } outer && outer.TryGetField(symbol, out var field))
            return new CapturedField(outer.ResolveField(field, host.MethodGenerator.TypeGenerator.CodeGen), outer);

        if (host.LambdaClosure is not null)
            return FindEnclosing(host, symbol);

        if (symbol is LocalSymbol && host.MethodSymbol.ContainingType is { } machine &&
            GetStorage(machine, symbol) is { } hoisted &&
            host.MethodGenerator.TypeGenerator.CodeGen.GetMemberBuilder(hoisted) is FieldBuilder builder)
            return new CapturedField(builder, null);

        return null;
    }

    internal static CapturedField? FindEnclosing(MethodBodyGenerator host, Symbol symbol)
    {
        for (var frame = host.LambdaClosure; frame is not null; frame = frame.Parent)
        {
            if (frame.TryGetField(symbol, out var field))
                return new CapturedField(frame.ResolveField(field, host.MethodGenerator.TypeGenerator.CodeGen), frame);
        }

        return null;
    }

    internal static bool TryLoad(MethodBodyGenerator host, TypeGenerator.LambdaClosure target)
    {
        // Check reachability before emitting any receiver loads.
        if (ReferenceEquals(target, host.OuterMethodClosure) && host.OuterMethodClosureLocal is { } storage)
        {
            host.ILGenerator.Emit(OpCodes.Ldloc, storage);
            return true;
        }

        for (var frame = host.LambdaClosure; frame is not null; frame = frame.Parent)
        {
            if (ReferenceEquals(frame, target))
            {
                LoadOwner(host, target);
                return true;
            }
        }

        return false;
    }

    internal static void LoadOwner(MethodBodyGenerator host, TypeGenerator.LambdaClosure? owner)
    {
        var il = host.ILGenerator;
        if (owner is null)
        {
            il.Emit(OpCodes.Ldarg_0);
            return;
        }

        if (ReferenceEquals(owner, host.OuterMethodClosure) && host.OuterMethodClosureLocal is { } storage)
        {
            il.Emit(OpCodes.Ldloc, storage);
            return;
        }

        LoadReceiver(host);
        for (var frame = host.LambdaClosure!; !ReferenceEquals(frame, owner); frame = frame.Parent!)
            il.Emit(OpCodes.Ldfld, frame.ResolveField(frame.ParentField!, host.MethodGenerator.TypeGenerator.CodeGen));
    }

    internal static void LoadReceiver(MethodBodyGenerator host)
    {
        var il = host.ILGenerator;
        if (host.LambdaClosure is not { } closure)
        {
            if (host.OuterMethodClosureLocal is not { } storage)
                throw new InvalidOperationException("No closure parameter available for this lambda.");

            il.Emit(OpCodes.Ldloc, storage);
            return;
        }

        var type = host.MethodSymbol.ContainingType;
        var field = type switch
        {
            SynthesizedAsyncStateMachineTypeSymbol machine => machine.GetConstructedMembers(machine.AsyncMethod).ThisField,
            SynthesizedIteratorTypeSymbol iterator => iterator.ClosureField,
            _ => null
        };
        il.Emit(OpCodes.Ldarg_0);
        if (field is null)
            return;

        var codeGen = host.MethodGenerator.TypeGenerator.CodeGen;
        il.Emit(OpCodes.Ldfld, codeGen.RuntimeSymbolResolver.GetFieldInfo(field));
        if (type is SynthesizedIteratorTypeSymbol)
            il.Emit(OpCodes.Castclass, closure.GetRuntimeType(codeGen));
    }

    internal static TypeGenerator.LambdaClosure? GetStateMachineLambdaClosure(MethodGenerator generator, MethodSymbol method)
    {
        if (method is not SourceLambdaSymbol { HasCaptures: true } lambda)
            return null;
        if (generator.LambdaClosure is { } existing)
            return existing;
        if (lambda.ContainingType is not { } containingType)
            return null;

        var owner = generator.TypeGenerator.CodeGen.GetOrCreateTypeGenerator(containingType);
        if (owner.GetMethodGenerator(lambda)?.LambdaClosure is { } methodClosure)
            return methodClosure;
        if (owner.TryGetLambdaClosure(lambda, out var closure))
            return closure;

        return owner.TypeBuilder is null ? null : owner.EnsureLambdaClosure(lambda);
    }
}
