using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class ExpressionBodyToBlockBodyAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9025";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Expression body can be block body",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Expression body can be converted to block body.",
        category: "Style",
        defaultSeverity: DiagnosticSeverity.Info);

    public override void Initialize(AnalysisContext context) =>
        BodyStyleAnalysis.Register(context, AnalyzeBody);

    private static void AnalyzeBody(SyntaxNodeAnalysisContext context)
    {
        if (BodyStyleAnalysis.GetLocation(context.Node, preferBlock: true) is { } location)
            context.ReportDiagnostic(Diagnostic.Create(Descriptor, location));
    }
}
