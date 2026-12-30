using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PEMethodSymbol
{
    bool IParameterConversionClassifier.TryClassifyParameterConversion(
        TypeSymbol argumentType, int parameterIndex, out ParameterConversionKind conversion)
    {
        conversion = ParameterConversionKind.None;
        if (argumentType.TypeKind == TypeKind.Error ||
            !PEParameterConversions.TryGetSpecialTypeMetadataName(argumentType.GetNonNullableType(), out var argumentMetadataName) ||
            !TryGetParameterRuntimeTypeMetadataName(parameterIndex, out var parameterMetadataName))
        {
            return false;
        }

        return PEParameterConversions.TryClassify(argumentMetadataName, parameterMetadataName, out conversion);
    }
}
