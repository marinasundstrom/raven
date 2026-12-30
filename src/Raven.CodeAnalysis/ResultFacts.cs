using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

// Names understood by compiler conveniences for Result. Payload members and
// arbitrary user unions are separate contracts, not aliases of these names.
internal static class ResultFacts
{
    public const string OkCaseName = "Ok";
    public const string FailureCaseName = "Failure";
    public const string LegacyErrorCaseName = "Error";

    public static bool IsCaseName(string name)
        => name is OkCaseName or FailureCaseName or LegacyErrorCaseName;

    public static UnionCaseTypeSymbol? FindFailureCase(UnionSymbol union)
    {
        UnionCaseTypeSymbol? legacy = null;
        foreach (var variant in union.DeclaredCaseTypes)
        {
            if (variant.Name == FailureCaseName)
                return variant;
            if (legacy is null && variant.Name == LegacyErrorCaseName)
                legacy = variant;
        }

        return legacy;
    }

    public static bool TryFindFailureCaseType(NamedTypeSymbol type, [NotNullWhen(true)] out NamedTypeSymbol? caseType)
        => type.TryFindUnionCaseType(FailureCaseName, out caseType)
            || type.TryFindUnionCaseType(LegacyErrorCaseName, out caseType);
}
