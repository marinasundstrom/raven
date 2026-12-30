using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class StateMachineEmission
{
    internal static TypeSymbol MapBodyType(TypeSymbol type, NamedTypeSymbol? owner, StateMachineServices services)
    {
        if (owner is null)
            return type;

        var definition = owner is ConstructedNamedTypeSymbol constructed ? constructed.ConstructedFrom : owner;
        // Iterator aliases handle nested references during emission.
        if (definition is SynthesizedAsyncStateMachineTypeSymbol ||
            (definition is SynthesizedIteratorTypeSymbol && type is TypeParameterSymbol))
            return StateMachineTypeSubstitution.ApplySlots(type, services, owner);

        return type;
    }

    internal static void EmitIterator(MethodBodyGenerator host, SynthesizedIteratorTypeSymbol machine)
    {
        var parameters = machine.TypeParameters;
        if (parameters.IsDefaultOrEmpty)
        {
            EmitIteratorCore(host, machine);
            return;
        }

        // Source method parameters refer to the corresponding state-owned slots.
        var generator = host.MethodGenerator.TypeGenerator;
        var types = new Type[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
            types[i] = generator.ResolveClrType(parameters[i]);

        using var aliases = generator.CodeGen.PushGenericParameterAliases(machine.IteratorMethod.TypeParameters, types);
        EmitIteratorCore(host, machine);
    }

    private static void EmitIteratorCore(MethodBodyGenerator host, SynthesizedIteratorTypeSymbol machine)
    {
        var method = host.MethodSymbol;
        var comparer = SymbolEqualityComparer.Default;
        if (comparer.Equals(method, machine.Constructor))
        {
            ConstructorEmission.EmitInitializer(host);
            host.ILGenerator.Emit(OpCodes.Ret);
            return;
        }

        var moveNext = comparer.Equals(method, machine.MoveNextMethod);
        var body = moveNext ? machine.MoveNextBody : GetIteratorBody(method, machine);
        if (body is null)
        {
            host.ILGenerator.Emit(OpCodes.Ret);
            return;
        }

        EmitBody(host, machine, machine.IteratorMethod, body, machine.OriginalBody, moveNext, machine.ClosureField is not null);
    }

    private static BoundBlockStatement? GetIteratorBody(MethodSymbol method, SynthesizedIteratorTypeSymbol machine)
    {
        var comparer = SymbolEqualityComparer.Default;
        if (comparer.Equals(method, machine.DisposeMethod))
            return machine.DisposeBody;
        if (comparer.Equals(method, machine.AsyncDisposeMethod))
            return machine.AsyncDisposeBody;
        if (comparer.Equals(method, machine.ResetMethod))
            return machine.ResetBody;
        if (comparer.Equals(method, machine.CurrentProperty.GetMethod))
            return machine.CurrentGetterBody;
        if (comparer.Equals(method, machine.NonGenericCurrentProperty?.GetMethod))
            return machine.NonGenericCurrentGetterBody;
        if (comparer.Equals(method, machine.GenericGetEnumeratorMethod))
            return machine.GenericGetEnumeratorBody;
        if (comparer.Equals(method, machine.NonGenericGetEnumeratorMethod))
            return machine.NonGenericGetEnumeratorBody;
        if (comparer.Equals(method, machine.AsyncMoveNextMethod))
            return machine.AsyncMoveNextBody;
        if (comparer.Equals(method, machine.AsyncGetEnumeratorMethod))
            return machine.AsyncGetEnumeratorBody;

        return null;
    }

    internal static void EmitAsync(MethodBodyGenerator host, SynthesizedAsyncStateMachineTypeSymbol machine)
    {
        var method = host.MethodSymbol;
        var comparer = SymbolEqualityComparer.Default;
        if (comparer.Equals(method, machine.Constructor))
        {
            EmitAsyncConstructor(host, machine);
            return;
        }

        var moveNext = comparer.Equals(method, machine.MoveNextMethod);
        var body = moveNext ? machine.MoveNextBody
            : comparer.Equals(method, machine.SetStateMachineMethod) ? machine.SetStateMachineBody : null;
        if (body is null)
        {
            host.ILGenerator.Emit(OpCodes.Ret);
            return;
        }

        var source = machine.AsyncMethod;
        var parameters = source.TypeParameters;
        if (parameters.IsDefaultOrEmpty)
        {
            EmitBody(host, machine, source, body, machine.OriginalBody, moveNext, true);
            return;
        }

        var types = new Type[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
            types[i] = host.ResolveClrType(machine.SubstituteAsyncMethodTypeParameters(parameters[i]));

        using var aliases = host.MethodGenerator.TypeGenerator.CodeGen.PushGenericParameterAliases(parameters, types);
        EmitBody(host, machine, source, body, machine.OriginalBody, moveNext, true);
    }

    private static void EmitAsyncConstructor(MethodBodyGenerator host, SynthesizedAsyncStateMachineTypeSymbol machine)
    {
        var il = host.ILGenerator;
        il.Emit(OpCodes.Ldarg_0);
        if (machine.IsValueType)
            il.Emit(OpCodes.Initobj, host.ResolveClrType(machine));
        else
        {
            il.Emit(OpCodes.Call, host.ResolveClrType(machine.BaseType!).GetConstructor(Type.EmptyTypes)!);
            var fields = machine.ConstructorFields;
            for (var i = 0; i < fields.Length; i++)
            {
                il.Emit(OpCodes.Ldarg_0);
                il.Emit(OpCodes.Ldarg, i + 1);
                il.Emit(OpCodes.Stfld, host.MethodGenerator.TypeGenerator.EnsureFieldBuilder(fields[i]));
            }
        }
        il.Emit(OpCodes.Ret);
    }

    private static void EmitBody(MethodBodyGenerator host, NamedTypeSymbol machine, MethodSymbol source,
        BoundBlockStatement body, BoundBlockStatement? original, bool moveNext, bool hasReceiver)
    {
        var previous = host.LambdaClosure;
        try
        {
            if (previous is null && hasReceiver)
                host.LambdaClosure = ClosureStorage.GetStateMachineLambdaClosure(host.MethodGenerator, source);

            if (moveNext)
            {
                var references = source.DeclaringSyntaxReferences;
                if (!references.IsDefaultOrEmpty && references[0]?.SyntaxTree is { } tree)
                    host.Compilation.GetSemanticModel(tree).RegisterLoweredSyntaxMappings(body, references[0].GetSyntax());

                body = MethodLocalEmission.PrepareStateMachine(host, source, original, body, machine);
            }

            host.EmitLoweredBody(body);
        }
        finally
        {
            host.LambdaClosure = previous;
        }
    }
}
