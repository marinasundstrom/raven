using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ExpressionTreeLoweringServices
{
    LocalSymbol ParameterLocal(string name, TypeSymbol type);
    TypeSymbol ArrayOf(TypeSymbol element);
    Conversion Classify(TypeSymbol source, TypeSymbol target);
}

internal sealed class ExpressionTreeLowering(ExpressionTreeLoweringServices services,
    NamedTypeSymbol expressionType, NamedTypeSymbol parameterType, TypeSymbol systemType,
    TypeSymbol stringType, TypeSymbol unitType)
{
    internal BoundExpression? Lower(BoundFunctionExpression lambda, NamedTypeSymbol callback, TypeSymbol target)
    {
        var locals = new Dictionary<ParameterSymbol, BoundLocalAccess>(SymbolEqualityComparer.Default);
        var statements = new List<BoundStatement>();
        foreach (var parameter in lambda.Parameters)
        {
            var initializer = Factory("Parameter", [TypeOf(parameter.Type), Name(parameter.Name)], parameterType);
            if (initializer is null)
                return null;

            var local = services.ParameterLocal($"exprParam_{parameter.Name}", parameterType);
            if (!locals.TryAdd(parameter, new BoundLocalAccess(local)))
                return null;
            statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, initializer)]));
        }

        var body = Body(lambda.Body, locals);
        if (body is null)
            return null;

        var parameters = new BoundExpression[locals.Count];
        var index = 0;
        foreach (var local in locals.Values)
            parameters[index++] = local;

        var array = new BoundCollectionExpression(services.ArrayOf(parameterType), parameters);
        var result = Factory("Lambda", [body, array], target, callback);
        if (result is null)
            return null;

        statements.Add(new BoundExpressionStatement(result));
        return new BoundBlockExpression(statements, unitType);
    }

    private BoundTypeOfExpression TypeOf(TypeSymbol type) => new(type, systemType);

    private BoundLiteralExpression Name(string name) => new(BoundLiteralExpressionKind.StringLiteral, name, stringType);

    private BoundExpression? Body(BoundExpression node, Dictionary<ParameterSymbol, BoundLocalAccess> locals)
    {
        switch (node)
        {
            case BoundParenthesizedExpression group:
                return Body(group.Expression, locals);
            case BoundParameterAccess parameter when locals.TryGetValue(parameter.Parameter, out var local):
                return local;
            case BoundParameterAccess or BoundLocalAccess or BoundLiteralExpression or BoundSelfExpression:
                // The Constant factory converts the value to object, including boxing.
                return node.Type is { } type ? Factory("Constant", [node, TypeOf(type)], expressionType) : null;
            case BoundConversionExpression conversion:
                if (conversion.IsChecked && conversion.IsUserDefined || conversion.Type is not { } destination)
                    return null;
                var value = Body(conversion.Expression, locals);
                return value is null ? null : Factory(conversion.IsChecked ? "ConvertChecked" : "Convert",
                    [value, TypeOf(destination)], expressionType);
            case BoundMemberAccessExpression { Member: FieldSymbol or PropertySymbol, Receiver: { } receiver } member:
                var instance = Body(receiver, locals);
                return instance is null ? null : Factory("PropertyOrField", [instance, Name(member.Member.Name)], expressionType);
            case BoundBinaryExpression binary:
                var operation = BinaryFactory(binary.Operator.OperatorKind);
                if (operation is null || Body(binary.Left, locals) is not { } left || Body(binary.Right, locals) is not { } right)
                    return null;
                return Factory(operation, [left, right], expressionType);
            case BoundUnaryExpression unary:
                var factory = unary.Operator.OperatorKind switch
                {
                    BoundUnaryOperatorKind.LogicalNot => "Not",
                    BoundUnaryOperatorKind.UnaryMinus => "Negate",
                    BoundUnaryOperatorKind.CheckedUnaryMinus => "NegateChecked",
                    _ => null
                };
                return factory is not null && Body(unary.Operand, locals) is { } operand
                    ? Factory(factory, [operand], expressionType) : null;
            case BoundInvocationExpression call when call.Method.IsStatic && call.Receiver is null or BoundTypeExpression:
                return StaticCall(call, locals);
            default:
                return null;
        }
    }

    private static string? BinaryFactory(BinaryOperatorKind kind)
    {
        if ((kind & BinaryOperatorKind.Checked) != 0)
        {
            return (kind & ~BinaryOperatorKind.Checked) switch
            {
                BinaryOperatorKind.Addition => "AddChecked",
                BinaryOperatorKind.Subtraction => "SubtractChecked",
                BinaryOperatorKind.Multiplication => "MultiplyChecked",
                _ => null
            };
        }

        return kind switch
        {
            BinaryOperatorKind.Addition => "Add",
            BinaryOperatorKind.Subtraction => "Subtract",
            BinaryOperatorKind.Multiplication => "Multiply",
            BinaryOperatorKind.Division => "Divide",
            BinaryOperatorKind.Equality => "Equal",
            BinaryOperatorKind.Inequality => "NotEqual",
            BinaryOperatorKind.GreaterThan => "GreaterThan",
            BinaryOperatorKind.GreaterThanOrEqual => "GreaterThanOrEqual",
            BinaryOperatorKind.LessThan => "LessThan",
            BinaryOperatorKind.LessThanOrEqual => "LessThanOrEqual",
            BinaryOperatorKind.LogicalAnd => "AndAlso",
            BinaryOperatorKind.LogicalOr => "OrElse",
            _ => null
        };
    }

    private BoundExpression? StaticCall(BoundInvocationExpression call, Dictionary<ParameterSymbol, BoundLocalAccess> locals)
    {
        var method = call.Method;
        if (method.ContainingType is not { } owner)
            return null;

        var arguments = new List<BoundExpression>();
        foreach (var argument in call.Arguments)
        {
            if (Body(argument, locals) is not { } lowered)
                return null;
            arguments.Add(lowered);
        }

        var types = method.IsGenericMethod ? method.TypeArguments : [];
        var typeArguments = new BoundExpression[types.Length];
        for (var i = 0; i < types.Length; i++)
            typeArguments[i] = TypeOf(types[i]);

        return Factory("Call", [TypeOf(owner), Name(method.Name),
            new BoundCollectionExpression(services.ArrayOf(systemType), typeArguments),
            new BoundCollectionExpression(services.ArrayOf(expressionType), arguments)], expressionType);
    }

    private BoundExpression? Factory(string name, BoundExpression[] arguments, TypeSymbol expected, NamedTypeSymbol? callback = null)
    {
        MethodSymbol? fallback = null;
        foreach (var member in expressionType.GetMembers(name))
        {
            if (member is not MethodSymbol candidate || !candidate.IsStatic ||
                candidate.IsGenericMethod != (callback is not null) || candidate.Parameters.Length != arguments.Length)
                continue;

            if (callback is not null && candidate.TypeParameters.Length != 1)
                continue;

            var method = callback is null ? candidate : candidate.Construct(callback);
            if (Invoke(method, arguments, expected, callback is not null, false) is { } result)
                return result;

            // Some profiles cannot classify the projected array types of the exact Call overload.
            if (name == "Call" && fallback is null && IsStaticCallFactory(method))
                fallback = method;
        }

        return fallback is null ? null : Invoke(fallback, arguments, expected, false, true);
    }

    private BoundExpression? Invoke(MethodSymbol method, BoundExpression[] arguments, TypeSymbol expected,
        bool convertResult, bool exactCall)
    {
        var parameters = method.Parameters;
        BoundExpression[]? converted = null;
        for (var i = 0; i < arguments.Length; i++)
        {
            var argument = arguments[i];
            if (argument.Type is not { } source)
                return null;

            var target = parameters[i].Type;
            var conversion = services.Classify(source, target);
            if (!conversion.Exists && !exactCall)
                return null;
            if (conversion.Exists && !conversion.IsIdentity)
            {
                converted ??= (BoundExpression[])arguments.Clone();
                converted[i] = new BoundConversionExpression(argument, target, conversion);
            }
        }

        var call = new BoundInvocationExpression(method, converted ?? arguments);
        if (SymbolEqualityComparer.Default.Equals(call.Type, expected))
            return call;

        var result = services.Classify(call.Type!, expected);
        if (!result.Exists)
            return null;

        return convertResult && !result.IsIdentity ? new BoundConversionExpression(call, expected, result) : call;
    }

    private bool IsStaticCallFactory(MethodSymbol method)
    {
        var parameters = method.Parameters;
        var comparer = SymbolEqualityComparer.Default;
        return comparer.Equals(parameters[0].Type, systemType) && comparer.Equals(parameters[1].Type, stringType) &&
            parameters[2].Type is ArrayTypeSymbol types && comparer.Equals(types.ElementType, systemType) &&
            parameters[3].Type is ArrayTypeSymbol expressions && comparer.Equals(expressions.ElementType, expressionType);
    }
}
