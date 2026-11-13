namespace Raven.CodeAnalysis;

internal interface RuntimeSelfTypeServices
{
    bool HasNativeSelfContract { get; }
    RuntimeSelfTypeContract? RuntimeSelfTypeContract { get; }
    TypeSymbol SelfImplementingType(TypeSymbol type);
    TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank = 1, int? fixedLength = null);
}
