using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

// Replays must use the parameter syntax and symbols from the initial bind.
internal sealed class BoundUnboundFunctionExpression(
    SourceLambdaSymbol lambdaSymbol,
    FunctionExpressionSyntax syntax,
    ImmutableArray<ParameterSyntax> parameterSyntaxes,
    ImmutableArray<NamedTypeSymbol> candidateDelegates,
    ImmutableArray<SuppressedLambdaDiagnostic> suppressedDiagnostics)
{
    public SourceLambdaSymbol LambdaSymbol { get; } = lambdaSymbol;
    public FunctionExpressionSyntax Syntax { get; } = syntax;
    public ImmutableArray<ParameterSyntax> ParameterSyntaxes { get; } = parameterSyntaxes;
    public ImmutableArray<ParameterSymbol> Parameters { get; } = lambdaSymbol.Parameters;
    public ImmutableArray<NamedTypeSymbol> CandidateDelegates { get; } = candidateDelegates.IsDefault ? [] : candidateDelegates;
    public ImmutableArray<SuppressedLambdaDiagnostic> SuppressedDiagnostics { get; } = suppressedDiagnostics.IsDefault ? [] : suppressedDiagnostics;

    internal static ImmutableArray<ParameterSyntax> GetParameterSyntaxes(FunctionExpressionSyntax syntax) => syntax switch
    {
        SimpleFunctionExpressionSyntax simple => [simple.Parameter],
        ParenthesizedFunctionExpressionSyntax group => group.ParameterList.Parameters.ToImmutableArray(),
        _ => throw new NotSupportedException("Unknown lambda syntax")
    };

    internal void ReportSuppressedDiagnostics(DiagnosticBag diagnostics)
    {
        foreach (var suppression in SuppressedDiagnostics)
            diagnostics.ReportLambdaParameterTypeCannotBeInferred(suppression.ParameterName, suppression.Location);
    }
}

internal readonly record struct SuppressedLambdaDiagnostic(string ParameterName, Location Location);
