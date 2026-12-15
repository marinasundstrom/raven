using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class RefSafetyContractAnalyzer
{
    public static void ReportWeakenedParameterContracts(
        MethodSymbol contractMethod,
        MethodSymbol implementationMethod,
        SeparatedSyntaxList<ParameterSyntax> parameterSyntaxes,
        DiagnosticBag diagnostics)
    {
        var contract = contractMethod.Parameters;
        var implementation = implementationMethod.Parameters;
        var count = Math.Min(contract.Length, implementation.Length);
        string? display = null;
        for (var i = 0; i < count; i++)
        {
            var contractParameter = contract[i];
            var implementationParameter = implementation[i];
            if (contractParameter.ScopedKind == ScopedKind.None ||
                implementationParameter.ScopedKind != ScopedKind.None)
            {
                continue;
            }

            var location = i < parameterSyntaxes.Count
                ? parameterSyntaxes[i].Identifier.GetLocation()
                : implementationParameter.Locations.FirstOrDefault() ?? Location.None;
            diagnostics.ReportScopedParameterContractCannotBeWeakened(
                implementationParameter.Name,
                display ??= contractMethod.ToDisplayString(),
                location);
        }
    }

    public static void ReportMismatchedPartialParameters(
        ImmutableArray<ScopedKind> existingScopedKinds,
        MethodSymbol incomingPart,
        SeparatedSyntaxList<ParameterSyntax> parameterSyntaxes,
        DiagnosticBag diagnostics)
    {
        var incoming = incomingPart.Parameters;
        var count = Math.Min(existingScopedKinds.Length, incoming.Length);
        for (var i = 0; i < count; i++)
        {
            var incomingParameter = incoming[i];
            if (existingScopedKinds[i] == incomingParameter.ScopedKind)
                continue;

            var location = i < parameterSyntaxes.Count
                ? parameterSyntaxes[i].Identifier.GetLocation()
                : incomingParameter.Locations.FirstOrDefault() ?? Location.None;
            diagnostics.ReportScopedParameterDoesNotMatchPartialDefinition(
                incomingParameter.Name,
                location);
        }
    }
}
