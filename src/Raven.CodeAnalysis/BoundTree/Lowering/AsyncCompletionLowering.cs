using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class AsyncCompletionLowering
{
    internal static BoundAssignmentStatement AssignState(TypeSymbol machine, FieldSymbol field, int state, TypeSymbol unit)
    {
        var value = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, state, field.Type);
        return new BoundAssignmentStatement(new BoundFieldAssignmentExpression(
            new BoundSelfExpression(machine), field, value, unit, requiresReceiverAddress: machine.IsValueType));
    }

    internal static BoundExpression? DefaultValue(TypeSymbol type) => type.SpecialType switch
    {
        SpecialType.System_Void => null,
        SpecialType.System_Unit => new BoundUnitExpression(type),
        _ => new BoundDefaultValueExpression(type)
    };

    internal static bool IsEmpty(BoundExpression? expression, bool acceptsResult) => expression switch
    {
        null or BoundUnitExpression or BoundLiteralExpression { Value: null } => true,
        BoundConversionExpression cast when cast.Conversion.IsIdentity => IsEmpty(cast.Expression, acceptsResult),
        BoundAsExpression cast when cast.Conversion.IsIdentity => IsEmpty(cast.Expression, acceptsResult),
        BoundMemberAccessExpression access when !acceptsResult =>
            access.Member is PropertySymbol or FieldSymbol && access.Member.Name == "CompletedTask" &&
            access.Member.ContainingType?.SpecialType == SpecialType.System_Threading_Tasks_Task,
        _ => false
    };

    internal static BoundExpressionStatement? SetResult(TypeSymbol machine, FieldSymbol builder,
        MethodSymbol? method, BoundExpression? result)
    {
        if (method is null)
            return null;

        var parameters = method.Parameters;
        BoundExpression[] arguments;
        if (parameters.Length == 1)
        {
            var value = result ?? DefaultValue(parameters[0].Type);
            if (value is null)
                return null;
            arguments = [value];
        }
        else if (parameters.Length == 0 && result is null)
        {
            arguments = [];
        }
        else
        {
            return null;
        }

        var receiver = new BoundMemberAccessExpression(new BoundSelfExpression(machine), builder);
        return new BoundExpressionStatement(new BoundInvocationExpression(method, arguments, receiver,
            requiresReceiverAddress: builder.Type.IsValueType));
    }
}
