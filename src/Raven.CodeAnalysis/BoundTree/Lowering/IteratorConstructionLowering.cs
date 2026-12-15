using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class IteratorConstructionLowering
{
    internal static BoundBlockStatement Rewrite(TypeInferenceMatchingServices services, MethodSymbol method,
        SynthesizedIteratorTypeSymbol machine)
    {
        var type = machine.GetConstructedStateMachine(method);
        var constructed = type as ConstructedNamedTypeSymbol;
        MethodSymbol constructor = constructed is null
            ? machine.Constructor
            : new SubstitutedMethodSymbol(machine.Constructor, constructed);
        var local = new SourceLocalSymbol("<>iter", type, true, method, method.ContainingType,
            method.ContainingNamespace, [], []);
        var creation = new BoundObjectCreationExpression(constructor, ImmutableArray<BoundExpression>.Empty);
        var parameters = method.Parameters;
        var receiver = machine.ThisField ?? machine.ClosureField;
        var statements = ImmutableArray.CreateBuilder<BoundStatement>(parameters.Length + (receiver is null ? 3 : 4));
        statements.Add(new BoundLocalDeclarationStatement(ImmutableArray.Create(new BoundVariableDeclarator(local, creation))));
        var unit = services.GetSpecialType(SpecialType.System_Unit);

        if (receiver is not null)
        {
            var field = Bind(receiver, constructed);
            statements.Add(Assign(local, field, new BoundSelfExpression(field.Type), unit));
        }

        // ParameterFields follows declaration order. Cancellation keeps a separate original token.
        var fields = machine.ParameterFields;
        var cancellation = machine.EnumeratorCancellationParameter;
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            var field = cancellation is not null && ReferenceEquals(machine.IteratorMethod.Parameters[i], cancellation)
                ? machine.EnumeratorCancellationOriginalParameterField ?? fields[i]
                : fields[i];
            statements.Add(Assign(local, Bind(field, constructed), new BoundParameterAccess(parameter), unit));
        }

        var state = Bind(machine.StateField, constructed);
        statements.Add(Assign(local, state, new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0, state.Type), unit));
        statements.Add(new BoundReturnStatement(IteratorHelperLowering.ConvertIfNeeded(services,
            new BoundLocalAccess(local), method.ReturnType)));
        return new BoundBlockStatement(statements.MoveToImmutable());
    }

    private static FieldSymbol Bind(FieldSymbol field, ConstructedNamedTypeSymbol? constructed) =>
        constructed is null ? field : new SubstitutedFieldSymbol(field, constructed);

    private static BoundAssignmentStatement Assign(LocalSymbol local, FieldSymbol field, BoundExpression value, TypeSymbol unit) =>
        new(new BoundFieldAssignmentExpression(new BoundLocalAccess(local), field, value, unit));
}
