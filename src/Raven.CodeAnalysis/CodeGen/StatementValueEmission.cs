using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class StatementValueEmission
{
    internal static IILocal Spill(Generator host, Type clrType, EmitInfo info, bool keepValueOnStack = false)
    {
        var il = host.ILGenerator;
        // A direct local can be reloaded after cleanup without another temporary.
        if (info.Local is { } local && !info.WasCaptured && !info.WasSpilledToLocal)
        {
            if (!keepValueOnStack)
                il.Emit(OpCodes.Pop);
            return local;
        }

        var temp = il.DeclareLocal(clrType);
        if (keepValueOnStack)
            il.Emit(OpCodes.Dup);
        il.Emit(OpCodes.Stloc, temp);
        return temp;
    }

    internal static void EmitReturn(Generator host, BoundExpression? expression)
    {
        if (expression is not null && TryEmitMoveNextReturn(host, expression))
            return;

        var body = host.MethodBodyGenerator;
        var returnType = body.GetEffectiveReturnTypeForEmission();
        if (returnType.IsNever())
        {
            if (expression is not null)
                new ExpressionGenerator(host, expression).Emit2();
            host.EmitUnexpectedNeverReturn();
            return;
        }

        var cleanup = DisposalEmission.FindFirst(host);
        var il = host.ILGenerator;
        var protectedExit = host.IsInsideExceptionHandler;
        if (expression is null)
        {
            DisposalEmission.EmitExit(cleanup);
        }
        else if (returnType.SpecialType == SpecialType.System_Void ||
                 (returnType.SpecialType == SpecialType.System_Unit && !body.RequiresUnitReturnValue))
        {
            var info = new ExpressionGenerator(host, expression, preserveResult: false).Emit2();
            if (info.HasValueOnStack)
                il.Emit(OpCodes.Pop);
            DisposalEmission.EmitExit(cleanup);
        }
        else
        {
            EmitReturnValue(host, expression, returnType, cleanup);
            if (protectedExit)
                il.Emit(OpCodes.Stloc, body.EnsureReturnValueLocal());
        }

        EmitExit(body, protectedExit);
    }

    private static void EmitReturnValue(Generator host, BoundExpression expression, TypeSymbol returnType, Scope? cleanup)
    {
        var operand = expression is BoundConversionExpression { Conversion.IsUnion: true } converted
            ? converted.Expression : expression;
        var source = operand.Type;
        var info = new ExpressionGenerator(host, operand, preserveResult: true).Emit2();
        if (cleanup is not null && source is not null)
        {
            var temp = Spill(host, host.ResolveClrType(source), info);
            DisposalEmission.EmitExit(cleanup);
            host.ILGenerator.Emit(OpCodes.Ldloc, temp);
        }
        else if (cleanup is not null)
        {
            DisposalEmission.EmitExit(cleanup);
        }

        if (source is null)
            return;

        var unionConversion = !ReferenceEquals(operand, expression);
        if (unionConversion || ValueConversionEmission.RequiresNullableProjectionConversion(source, returnType))
        {
            var conversion = host.Compilation.ClassifyConversion(source, returnType);
            if (conversion.Exists && (!unionConversion || !conversion.IsIdentity))
            {
                host.EmitConversion(source, returnType, conversion);
                source = returnType;
            }
        }

        if (source.IsValueType && returnType.SpecialType == SpecialType.System_Object)
            host.ILGenerator.Emit(OpCodes.Box, host.ResolveClrType(source));
    }

    private static SynthesizedAsyncStateMachineTypeSymbol.ConstructedMembers? GetMoveNextMembers(Generator host)
    {
        var method = host.MethodSymbol;
        var owner = method.ContainingType;
        SynthesizedAsyncStateMachineTypeSymbol.ConstructedMembers members;
        if (owner is SynthesizedAsyncStateMachineTypeSymbol machine)
        {
            if (!SymbolEqualityComparer.Default.Equals(method, machine.MoveNextMethod))
                return null;
            members = machine.GetConstructedMembers(machine.AsyncMethod);
        }
        else if (owner is ConstructedNamedTypeSymbol { ConstructedFrom: SynthesizedAsyncStateMachineTypeSymbol definition })
        {
            members = definition.GetConstructedMembers(definition.AsyncMethod);
            if (!SymbolEqualityComparer.Default.Equals(method.OriginalDefinition, members.MoveNext.OriginalDefinition))
                return null;
        }
        else
        {
            return null;
        }

        return members;
    }

    internal static void EmitPropagationReturn(Generator host, TypeSymbol result)
    {
        var cleanup = DisposalEmission.FindFirst(host);
        var il = host.ILGenerator;
        if (GetMoveNextMembers(host) is { } members)
        {
            var temp = Spill(host, host.ResolveClrType(result), EmitInfo.ForValue());
            DisposalEmission.EmitExit(cleanup);
            CompleteMoveNext(host, members, result, temp);
            return;
        }

        if (host.ExceptionExitLabel is { } exit)
        {
            il.Emit(OpCodes.Stloc, host.MethodBodyGenerator.EnsureReturnValueLocal());
            DisposalEmission.EmitExit(cleanup);
            il.Emit(OpCodes.Leave, exit);
            return;
        }

        if (cleanup is not null)
        {
            var temp = Spill(host, host.ResolveClrType(result), EmitInfo.ForValue());
            DisposalEmission.EmitExit(cleanup);
            il.Emit(OpCodes.Ldloc, temp);
        }
        il.Emit(OpCodes.Ret);
    }

    private static bool TryEmitMoveNextReturn(Generator host, BoundExpression expression)
    {
        if (GetMoveNextMembers(host) is not { } members)
            return false;

        var cleanup = DisposalEmission.FindFirst(host);
        var source = expression.Type;
        var info = new ExpressionGenerator(host, expression, preserveResult: true).Emit2();
        var temp = source is null ? null : Spill(host, host.ResolveClrType(source), info);
        DisposalEmission.EmitExit(cleanup);

        CompleteMoveNext(host, members, source, temp);
        return true;
    }

    private static void CompleteMoveNext(Generator host, SynthesizedAsyncStateMachineTypeSymbol.ConstructedMembers members,
        TypeSymbol? source, IILocal? temp)
    {
        var method = host.MethodSymbol;
        var il = host.ILGenerator;
        var resolver = host.MethodGenerator.TypeGenerator.CodeGen.RuntimeSymbolResolver;
        il.Emit(OpCodes.Ldarg_0);
        il.Emit(OpCodes.Ldc_I4, -2);
        il.Emit(OpCodes.Stfld, resolver.GetFieldInfo(members.StateField));

        if (members.StateMachineBuilderMembers.SetResult is { } setResult && temp is not null && source is not null)
        {
            il.Emit(OpCodes.Ldarg_0);
            il.Emit(OpCodes.Ldflda, resolver.GetFieldInfo(members.BuilderField));
            il.Emit(OpCodes.Ldloc, temp);
            if (!SymbolEqualityComparer.Default.Equals(source, method.ReturnType))
            {
                var conversion = host.Compilation.ClassifyConversion(source, method.ReturnType);
                if (conversion.Exists && !conversion.IsIdentity)
                    host.EmitConversion(source, method.ReturnType, conversion);
            }
            il.Emit(OpCodes.Call, host.GetMethodInfo(setResult));
        }

        EmitExit(host.MethodBodyGenerator, host.IsInsideExceptionHandler);
    }

    private static void EmitExit(MethodBodyGenerator body, bool protectedExit)
    {
        if (protectedExit)
            body.ILGenerator.Emit(OpCodes.Leave, body.GetOrCreateReturnLabel());
        else
            body.ILGenerator.Emit(OpCodes.Ret);
    }

    internal static void EmitThrow(Generator host, BoundExpression? expression)
    {
        if (expression is null)
        {
            DisposalEmission.EmitExit(DisposalEmission.FindFirst(host));
            host.ILGenerator.Emit(OpCodes.Rethrow);
            return;
        }

        var info = new ExpressionGenerator(host, expression).Emit2();
        EmitThrownValue(host, expression.Type, info);
    }

    internal static void EmitThrownValue(Generator host, TypeSymbol? source, EmitInfo info)
    {
        var il = host.ILGenerator;
        var cleanup = DisposalEmission.FindFirst(host);
        if (source is null or { TypeKind: TypeKind.Error })
        {
            il.Emit(OpCodes.Pop);
            DisposalEmission.EmitExit(cleanup);
            il.Emit(OpCodes.Ldnull);
        }
        else
        {
            var clr = cleanup is not null || source.IsValueType ? host.ResolveClrType(source) : null;
            if (cleanup is not null)
            {
                var temp = Spill(host, clr!, info);
                DisposalEmission.EmitExit(cleanup);
                il.Emit(OpCodes.Ldloc, temp);
            }

            if (source.IsValueType)
                il.Emit(OpCodes.Box, clr!);
            if (host.Compilation.GetTypeByMetadataName("System.Exception") is { TypeKind: not TypeKind.Error } exception)
                il.Emit(OpCodes.Castclass, host.ResolveClrType(exception));
        }
        il.Emit(OpCodes.Throw);
    }

    internal static void EmitExpression(Generator host, BoundExpression expression)
    {
        // Abrupt expressions leave no result for the enclosing statement to pop.
        switch (expression)
        {
            case BoundReturnExpression returned:
                EmitReturn(host, returned.Expression);
                return;
            case BoundThrowExpression thrown:
                EmitThrow(host, thrown.Expression);
                return;
        }

        var type = expression.Type;
        if (BoundNodeFacts.IsAbruptExpression(expression) ||
            type?.SpecialType is SpecialType.System_Void or SpecialType.System_Unit ||
            (type?.UnwrapLiteralType() ?? type) is NullableTypeSymbol { UnderlyingType.SpecialType: SpecialType.System_Unit })
        {
            new ExpressionGenerator(host, expression, EmitContext.None).Emit2();
            return;
        }

        new ExpressionGenerator(host, expression, EmitContext.Value).Emit2();
        host.ILGenerator.Emit(OpCodes.Pop);
    }

    internal static void EmitAssignment(Generator host, BoundAssignmentExpression expression)
        => new ExpressionGenerator(host, expression, preserveResult: false).Emit();
}
