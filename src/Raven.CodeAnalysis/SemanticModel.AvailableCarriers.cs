using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private UnionSymbol? GetAvailableCarrier(ExpressionSyntax expression, bool allowBindingFallback)
    {
        if (!TryGetAvailableTypeInfo(expression, out var info))
        {
            if (!allowBindingFallback)
                return null;

            info = GetTypeInfo(expression);
        }

        var operand = (info.Type ?? info.ConvertedType)?.GetNonNullableType();
        return operand is NamedTypeSymbol { TypeKind: not TypeKind.Error } named ? named.TryGetUnion() : null;
    }

    private bool TryGetAvailablePropagationExpressionType(
        PropagateExpressionSyntax expression,
        [NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;
        if (GetAvailableCarrier(expression.Expression, allowBindingFallback: false) is not { } carrier)
            return false;

        var success = carrier.Name switch
        {
            "Result" => ResultFacts.OkCaseName,
            OptionalFacts.TypeName => OptionalFacts.SomeCaseName,
            _ => null
        };
        if (success is null || FindCarrierCase(carrier, success) is not { } variant)
            return false;

        var parameters = variant.ConstructorParameters;
        if (parameters.IsDefaultOrEmpty || parameters.Length != 1 || parameters[0].Type.TypeKind == TypeKind.Error)
            return false;

        type = TypeSymbolNormalization.NormalizeForInference(parameters[0].Type);
        return type.TypeKind != TypeKind.Error;
    }

    private static UnionCaseTypeSymbol? FindCarrierCase(UnionSymbol carrier, string name)
    {
        foreach (var variant in carrier.DeclaredCaseTypes)
        {
            if (variant.Name == name)
                return variant;
        }

        return null;
    }

    internal bool TryGetCarrierFailureInfo(
        ExpressionSyntax carrierExpression,
        out string caseName,
        out TypeSymbol? payloadType,
        out bool hasPayload,
        bool allowBindingFallback = false)
    {
        caseName = string.Empty;
        payloadType = null;
        hasPayload = false;
        if (GetAvailableCarrier(carrierExpression, allowBindingFallback) is not { } carrier)
            return false;

        if (carrier.Name == OptionalFacts.TypeName)
        {
            if (FindCarrierCase(carrier, OptionalFacts.NoneCaseName) is not { } none)
                return false;

            caseName = none.Name;
            return true;
        }

        if (carrier.Name != "Result" || ResultFacts.FindFailureCase(carrier) is not { } failure)
            return false;

        var parameters = failure.ConstructorParameters;
        if (!parameters.IsDefaultOrEmpty)
        {
            if (parameters.Length != 1)
                return false;

            payloadType = TypeSymbolNormalization.NormalizeForInference(parameters[0].Type);
            hasPayload = true;
        }

        caseName = failure.Name;
        return payloadType is null || payloadType.TypeKind != TypeKind.Error;
    }
}
