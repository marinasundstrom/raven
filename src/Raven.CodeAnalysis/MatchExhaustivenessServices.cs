namespace Raven.CodeAnalysis;

// Compiler services needed by coverage; the evaluator owns exhaustiveness rules.
internal interface MatchExhaustivenessServices
{
    TypeSymbol NullTypeSymbol { get; }

    Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined);
}
