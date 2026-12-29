using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class PreferDuLinqExtensionsAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9014";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Prefer DU LINQ extensions",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Prefer '{0}' here.",
        category: "ErrorHandling",
        defaultSeverity: DiagnosticSeverity.Warning);

    public override void Initialize(AnalysisContext context)
        => context.RegisterSyntaxNodeAction(AnalyzeInvocation, SyntaxKind.InvocationExpression);

    private static void AnalyzeInvocation(SyntaxNodeAnalysisContext context)
    {
        if (context.Node is not InvocationExpressionSyntax invocation)
            return;

        // Conditional receiver binding paths can throw in symbol resolution and are
        // outside the scope of this preference rule.
        var expression = invocation.Expression;
        if (expression is ReceiverBindingExpressionSyntax)
            return;

        MethodSymbol? method;
        try
        {
            method = context.SemanticModel.GetSymbolInfo(invocation).Symbol as MethodSymbol;
        }
        catch (NotSupportedException)
        {
            return;
        }

        if (method is null || PreferredAlternative(method.Name) is not { } preferredName)
            return;

        if (method.ContainingType?.Name is not ("Enumerable" or "Queryable" or "ParallelEnumerable") ||
            method.ContainingNamespace?.ToMetadataName() != "System.Linq")
            return;

        var location = expression switch
        {
            MemberAccessExpressionSyntax access => access.Name.GetLocation(),
            _ => expression.GetLocation()
        };
        context.ReportDiagnostic(Diagnostic.Create(Descriptor, location, preferredName));
    }

    private static string? PreferredAlternative(string name) =>
        name switch
        {
            "First" => "FirstOrError",
            "FirstOrDefault" => "FirstOrNone",
            "Single" => "SingleOrError",
            "SingleOrDefault" => "SingleOrNone",
            "Last" => "LastOrError",
            "LastOrDefault" => "LastOrNone",
            "ElementAt" => "ElementAtOrError",
            "ElementAtOrDefault" => "ElementAtOrNone",
            _ => null
        };
}
