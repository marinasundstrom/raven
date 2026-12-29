using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class SingleStatementBlockBodyAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9024";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Block body can be expression body",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Single-statement block body can be converted to expression body.",
        category: "Style",
        defaultSeverity: DiagnosticSeverity.Info);

    public override void Initialize(AnalysisContext context) =>
        BodyStyleAnalysis.Register(context, AnalyzeBody);

    private static void AnalyzeBody(SyntaxNodeAnalysisContext context)
    {
        if (BodyStyleAnalysis.GetLocation(context.Node, preferBlock: false) is { } location)
            context.ReportDiagnostic(Diagnostic.Create(Descriptor, location));
    }
}
