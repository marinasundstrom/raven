using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal bool TryGetAvailableTypeInfo(ExpressionSyntax expression, out TypeInfo typeInfo)
    {
        if (TryGetCachedTypeInfo(expression, out typeInfo) &&
            HasNonErrorTypeInfo(typeInfo))
        {
            if (expression.Kind == SyntaxKind.SuppressNullableWarningExpression &&
                (typeInfo.Type ?? typeInfo.ConvertedType) is { } suppressedType)
            {
                var nonNullableType = suppressedType.GetNonNullableType();
                typeInfo = new TypeInfo(
                    nonNullableType,
                    nonNullableType,
                    ComputeConversion(nonNullableType, nonNullableType));
            }

            if (TryGetContextualConvertedType(expression, typeInfo.Type, out var contextualConvertedType) &&
                !SymbolEqualityComparer.Default.Equals(typeInfo.ConvertedType, contextualConvertedType))
            {
                typeInfo = new TypeInfo(
                    typeInfo.Type,
                    contextualConvertedType,
                    ComputeConversion(typeInfo.Type, contextualConvertedType));
                StoreTypeMapping(expression, typeInfo);
            }

            return true;
        }

        var available = GetAvailableSyntaxType(expression) ?? GetAvailableBoundType(expression) ?? GetAvailableReferenceType(expression);
        if (available is null)
        {
            typeInfo = new TypeInfo(null, null);
            return false;
        }

        typeInfo = available;
        StoreTypeMapping(expression, typeInfo);
        return true;
    }

    private TypeInfo AvailableIdentity(TypeSymbol type)
        => new(type, type, ComputeConversion(type, type));

    private TypeInfo AvailableTargetConversion(ExpressionSyntax expression, TypeSymbol type)
    {
        var converted = TryGetTargetTypeForExpression(expression, out var target) && target is { TypeKind: not TypeKind.Error }
            ? target
            : type;
        return new TypeInfo(type, converted, ComputeConversion(type, converted));
    }

    private TypeInfo? GetAvailableSyntaxType(ExpressionSyntax expression)
    {
        if (TryGetAvailableLiteralType(expression, out var literal) && literal is { TypeKind: not TypeKind.Error })
            return AvailableTargetConversion(expression, literal);

        switch (expression)
        {
            case IdentifierNameSyntax identifier when TryGetAvailableVisibleLocalType(identifier, out var local):
                return AvailableIdentity(local);
            case WithExpressionSyntax withExpression when TryGetWithReceiverType(withExpression.Expression, out var receiver)
                && receiver is { TypeKind: not TypeKind.Error }:
                return AvailableIdentity(receiver);
            case PrefixOperatorExpressionSyntax { Kind: SyntaxKind.AwaitExpression } awaited
                when TryGetAvailableAwaitExpressionType(awaited, out var result) && result.TypeKind != TypeKind.Error:
                return AvailableIdentity(result);
            case PostfixOperatorExpressionSyntax { Kind: SyntaxKind.SuppressNullableWarningExpression } suppression
                when TryGetAvailableTypeInfo(suppression.Expression, out var operand)
                && (operand.Type ?? operand.ConvertedType) is { TypeKind: not TypeKind.Error, IsNullable: true } nullable:
                // A non-nullable operand may be a carrier whose output requires binding.
                return AvailableIdentity(nullable.GetNonNullableType());
            case PropagateExpressionSyntax propagation when TryGetAvailablePropagationExpressionType(propagation, out var payload)
                && payload.TypeKind != TypeKind.Error:
                return AvailableIdentity(payload);
            case TryExpressionSyntax attempt when TryGetAvailableTryExpressionType(attempt, out var carrier)
                && carrier.TypeKind != TypeKind.Error:
                return AvailableIdentity(carrier);
            case InfixOperatorExpressionSyntax infix:
                return GetAvailableInfixExpressionType(infix);
            case FunctionExpressionSyntax function when TryGetAvailableOrCachedFunctionExpressionDelegateType(function, out var callable)
                && callable is { TypeKind: not TypeKind.Error }:
                return AvailableIdentity(callable);
            default:
                return null;
        }
    }

    private TypeInfo? GetAvailableBoundType(ExpressionSyntax expression)
    {
        if (TryGetCachedBoundNode(expression) is not BoundExpression bound || IsLikelyStaleFunctionBodyNode(bound))
            return null;

        var type = bound.Type;
        var converted = bound.GetConvertedType() ?? type;
        if (TryGetContextualConvertedType(expression, type, out var contextual))
            converted = contextual;

        if (type is not { TypeKind: not TypeKind.Error } && converted is not { TypeKind: not TypeKind.Error })
            return null;

        var conversion = bound switch
        {
            BoundConversionExpression cast => cast.Conversion,
            BoundAsExpression asExpression => asExpression.Conversion,
            _ => ComputeConversion(type, converted)
        };
        return new TypeInfo(type, converted, conversion);
    }

    private TypeInfo? GetAvailableReferenceType(ExpressionSyntax expression)
    {
        if (expression is MemberAccessExpressionSyntax member && GetAvailableMemberAccessTypeInfo(member) is { } info)
            return info;

        if (expression is InvocationExpressionSyntax invocation && GetAvailableInvocationType(invocation) is { } inferred)
        {
            var converted = TryGetContextualConvertedType(expression, inferred, out var contextual) ? contextual : inferred;
            return new TypeInfo(inferred, converted, ComputeConversion(inferred, converted));
        }

        if (expression is InfixOperatorExpressionSyntax
            {
                OperatorToken.Kind: SyntaxKind.PipeToken,
                Right: InvocationExpressionSyntax pipeInvocation
            } pipe &&
            TryGetAvailablePipeInvocationCandidates(pipeInvocation, out var candidates) &&
            TryGetAvailableTypeInfo(pipe.Left, out var receiver) &&
            (receiver.Type ?? receiver.ConvertedType) is { TypeKind: not TypeKind.Error } receiverType)
        {
            // Candidates are ranked. An open result must wait for full inference.
            var result = GetAvailablePipeInvocationReturnType(candidates[0], receiverType);
            return result is not null && IsUsefulAvailableExpressionType(result) ? AvailableIdentity(result) : null;
        }

        if (expression is IdentifierNameSyntax identifier && TryGetEnclosingParameterTypeFromSyntax(identifier, out var parameter))
            return AvailableIdentity(parameter);

        if (TryGetAvailableSymbolInfo(expression, out var symbolInfo) &&
            GetTypeFromSymbol(symbolInfo.Symbol?.UnderlyingSymbol ?? symbolInfo.Symbol) is { TypeKind: not TypeKind.Error } symbolType)
            return AvailableIdentity(symbolType);

        return null;
    }

    private TypeSymbol? GetAvailableInvocationType(InvocationExpressionSyntax invocation)
    {
        if (!TryGetAvailableInvocationCandidates(invocation, out var candidates))
            return null;

        if (TryGetBestAvailableInvocationReturnType(invocation, candidates, out var inferred) && inferred is not null)
            return inferred;

        if (TryGetCommonAvailableInvocationReturnType(candidates, out inferred) && inferred is not null)
            return inferred;

        if (TryGetAvailableInvocationSymbolInfo(invocation, out var info) &&
            info.Symbol is MethodSymbol method &&
            GetInvocationReturnType(method) is { } selected && IsUsefulAvailableExpressionType(selected))
            return selected;

        return null;
    }
}
