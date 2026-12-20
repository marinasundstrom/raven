using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class AsyncKickoffLowering
{
    internal static BoundBlockStatement Rewrite(SynthesizedAsyncStateMachineTypeSymbol machine, MethodSymbol method)
    {
        var members = machine.GetConstructedMembers(method);
        var type = members.StateMachineType;
        var builder = members.AsyncMethodBuilderMembers;
        var unit = machine.Services.GetSpecialType(SpecialType.System_Unit);
        var local = new SourceLocalSymbol("<>async", type, true, method, method.ContainingType, method.ContainingNamespace, [], []);
        var parameters = method.Parameters;
        var byAddress = type.IsValueType;
        var statements = new List<BoundStatement>(byAddress ? parameters.Length + 6 : 5);

        // Heap constructors capture the receiver and arguments in declaration order.
        BoundExpression? initializer = null;
        if (!byAddress)
        {
            var arguments = ImmutableArray.CreateBuilder<BoundExpression>(parameters.Length + (members.ThisField is null ? 0 : 1));
            if (members.ThisField is { } receiver)
                arguments.Add(new BoundSelfExpression(receiver.Type));
            foreach (var parameter in parameters)
                arguments.Add(new BoundParameterAccess(parameter));
            initializer = new BoundObjectCreationExpression(members.Constructor, arguments.MoveToImmutable());
        }

        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, initializer)]));
        if (byAddress)
        {
            if (members.ThisField is { } receiver)
                statements.Add(Assign(local, receiver, new BoundSelfExpression(receiver.Type), unit, true));
            foreach (var parameter in parameters)
            {
                if (members.ParameterFields.TryGetValue(parameter, out var field))
                    statements.Add(Assign(local, field, new BoundParameterAccess(parameter), unit, true));
            }
        }

        var state = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, -1, members.StateField.Type);
        statements.Add(Assign(local, members.StateField, state, unit, byAddress));
        if (builder.Create is { } create)
            statements.Add(Assign(local, builder.BuilderField, new BoundInvocationExpression(create, []), unit, byAddress));

        // Generic kickoff still uses MoveNext directly until generic Start projection is reliable.
        BoundInvocationExpression invocation;
        if (builder.Start is { } start && !machine.AsyncMethod.IsGenericMethod)
        {
            var target = start.IsGenericMethod ? start.Construct(type) : start;
            BoundExpression argument = target.Parameters[0].RefKind == RefKind.None
                ? new BoundLocalAccess(local)
                : new BoundAddressOfExpression(local, type);
            var access = new BoundMemberAccessExpression(new BoundLocalAccess(local), builder.BuilderField);
            invocation = new BoundInvocationExpression(target, [argument], access,
                requiresReceiverAddress: builder.BuilderField.Type.IsValueType);
        }
        else
        {
            invocation = new BoundInvocationExpression(members.MoveNext, [], new BoundLocalAccess(local),
                requiresReceiverAddress: byAddress);
        }

        statements.Add(new BoundExpressionStatement(invocation));
        statements.Add(new BoundReturnStatement(ReturnValue(method.ReturnType, builder, local)));
        return new BoundBlockStatement(statements);
    }

    private static BoundAssignmentStatement Assign(SourceLocalSymbol local, FieldSymbol field, BoundExpression value,
        TypeSymbol unit, bool byAddress) =>
        new(new BoundFieldAssignmentExpression(new BoundLocalAccess(local), field, value, unit, requiresReceiverAddress: byAddress));

    private static BoundExpression? ReturnValue(TypeSymbol type, SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers builder,
        SourceLocalSymbol local)
    {
        if (type.SpecialType == SpecialType.System_Void)
            return null;
        if (builder.TaskProperty is not { } task)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null!, type);

        var access = new BoundMemberAccessExpression(new BoundLocalAccess(local), builder.BuilderField);
        var result = new BoundMemberAccessExpression(access, task);
        return SymbolEqualityComparer.Default.Equals(task.Type, type)
            ? result
            : new BoundConversionExpression(result, type, new Conversion(isImplicit: true, isIdentity: true));
    }

    internal static BoundBlockStatement? SetStateMachineBody(SynthesizedAsyncStateMachineTypeSymbol machine)
    {
        var builder = machine.GetBuilderMembers(machine.AsyncMethod);
        var parameters = machine.SetStateMachineMethod.Parameters;
        if (builder.SetStateMachine is not { } method || parameters.IsEmpty)
            return null;

        var target = machine.SubstituteAsyncMethodTypeParameters(method);
        var access = new BoundMemberAccessExpression(new BoundSelfExpression(machine), builder.BuilderField);
        var call = new BoundInvocationExpression(target, [new BoundParameterAccess(parameters[0])], access,
            requiresReceiverAddress: builder.BuilderField.Type.IsValueType);
        var unit = machine.Services.GetSpecialType(SpecialType.System_Unit);
        return new BoundBlockStatement([
            AsyncCompletionLowering.AssignState(machine, machine.StateField, -1, unit),
            new BoundExpressionStatement(call)
        ]);
    }
}
