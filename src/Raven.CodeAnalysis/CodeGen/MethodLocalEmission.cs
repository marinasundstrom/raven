using System;
using System.Collections.Immutable;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class MethodLocalEmission
{
    internal static void Declare(MethodBodyGenerator host, Scope scope, BoundBlockStatement block)
    {
        var locals = new LocalCollector();
        locals.Visit(block);

        var method = host.MethodSymbol;
        if (host.OuterMethodClosure is null &&
            method.ContainingType is not (SynthesizedAsyncStateMachineTypeSymbol or SynthesizedIteratorTypeSymbol))
        {
            PrepareClosure(host, method, block, block, null);
        }

        foreach (var (local, pinned) in locals.Locals)
        {
            // An early return in an initializer can leave an unreachable declaration untyped.
            if (local is SourceFunctionValueSymbol || local.Type is not { } type || host.IsHoisted(local))
                continue;

            // Nested scopes reuse the slot declared by the method.
            if (scope.GetLocal(local) is { } existing)
            {
                scope.AddLocal(local, existing);
                continue;
            }

            var runtimeType = host.ResolveClrType(type);
            if (runtimeType is null)
            {
                var display = type.ToDisplayString(SymbolDisplayFormat.FullyQualifiedFormat);
                throw new InvalidOperationException($"Failed to resolve CLR type for local '{local.Name}' of type '{display}' in method '{method}'.");
            }

            var builder = host.ILGenerator.DeclareLocal(runtimeType, pinned);
            if (ShouldEmitDebugName(local))
                builder.SetLocalSymInfo(local.Name);
            scope.AddLocal(local, builder);
        }
    }

    private static bool ShouldEmitDebugName(LocalSymbol local)
    {
        if (local.Name.StartsWith("<", StringComparison.Ordinal))
            return false;

        foreach (var location in local.Locations)
        {
            if (location is { IsInSource: true })
                return true;
        }

        return false;
    }

    internal static BoundBlockStatement PrepareStateMachine(MethodBodyGenerator host, MethodSymbol method,
        BoundBlockStatement? originalBody, BoundBlockStatement body, NamedTypeSymbol machine)
    {
        if (host.LambdaClosure is not null || method is not SourceMethodSymbol || originalBody is null)
            return body;

        return PrepareClosure(host, method, originalBody, body, machine);
    }

    private static TypeGenerator GetClosureOwner(TypeGenerator generator, MethodSymbol method, NamedTypeSymbol? machine)
    {
        // MoveNext belongs to a generated type. The source method owns the closure.
        if (machine is null)
            return generator;

        return generator.CodeGen.GetOrCreateTypeGenerator(method.ContainingType!);
    }

    private static BoundBlockStatement PrepareClosure(MethodBodyGenerator host, MethodSymbol method,
        BoundBlockStatement originalBody, BoundBlockStatement body, NamedTypeSymbol? machine)
    {
        var captures = new HoistedLocalsCollector(method);
        captures.Visit(originalBody);
        if (captures.CapturedSymbols.Count == 0)
            return body;

        var owner = GetClosureOwner(host.MethodGenerator.TypeGenerator, method, machine);
        var codeGen = owner.CodeGen;
        var closure = owner.EnsureSharedMethodClosure(method, captures.CapturedSymbols.ToImmutableArray(),
            captures.LambdaSymbols, captures.LocalFunctionSymbols);
        var runtimeType = closure.GetRuntimeType(codeGen);
        var storage = host.RegisterSharedClosure(closure, runtimeType, captures.CapturedSymbols);
        if (machine is not null)
            return StateMachineClosure.Emit(host, closure, runtimeType, storage, captures.CapturedSymbols, body, machine);

        var il = host.ILGenerator;
        var isDefinition = runtimeType == closure.TypeBuilder;
        var constructor = isDefinition ? closure.Constructor : TypeBuilder.GetConstructor(runtimeType, closure.Constructor);
        il.Emit(OpCodes.Newobj, constructor);
        il.Emit(OpCodes.Stloc, storage);

        if (host.LambdaClosure is { } parent && !ReferenceEquals(parent, closure))
        {
            closure.SetParent(parent, codeGen);
            il.Emit(OpCodes.Ldloc, storage);
            host.EmitLoadClosure();
            il.Emit(OpCodes.Stfld, closure.ResolveField(closure.ParentField!, codeGen));
        }

        // Local assignments initialize their own fields. Copy parameters and self at entry.
        foreach (var captured in captures.CapturedSymbols)
        {
            if (captured is LocalSymbol || !closure.TryGetField(captured, out var field))
                continue;

            il.Emit(OpCodes.Ldloc, storage);
            if (!TryLoadEnclosingCapture(host, captured))
            {
                switch (captured)
                {
                    case ParameterSymbol parameter:
                        il.Emit(OpCodes.Ldarg, host.GetParameterPosition(parameter));
                        break;
                    case TypeSymbol receiver:
                        if (method.IsStatic)
                            il.Emit(OpCodes.Ldnull);
                        else
                            VariableAccessEmission.EmitReceiverValue(host, receiver);
                        break;
                }
            }

            il.Emit(OpCodes.Stfld, isDefinition ? field : TypeBuilder.GetField(runtimeType, field));
        }

        return body;
    }

    private static bool TryLoadEnclosingCapture(MethodBodyGenerator host, Symbol symbol)
    {
        // The incoming receiver of a lambda is its closure, not the source instance.
        if (ClosureStorage.FindEnclosing(host, symbol) is not { } capture)
            return false;

        host.EmitLoadCaptureOwner(capture);
        host.ILGenerator.Emit(OpCodes.Ldfld, capture.Field);
        return true;
    }
}
