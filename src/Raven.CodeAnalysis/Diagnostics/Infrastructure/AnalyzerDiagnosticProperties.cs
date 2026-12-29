namespace Raven.CodeAnalysis.Diagnostics;

internal static class AnalyzerDiagnosticProperties
{
    public const string AnalyzerName = "Raven.AnalyzerName";

    public static Diagnostic WithAnalyzerOrigin(Diagnostic diagnostic, DiagnosticAnalyzer analyzer)
    {
        var type = analyzer.GetType();
        return new(diagnostic.Descriptor, diagnostic.Location, diagnostic.GetMessageArgs(),
            diagnostic.Severity, diagnostic.IsSuppressed,
            diagnostic.Properties.SetItem(AnalyzerName, type.FullName ?? type.Name));
    }
}
