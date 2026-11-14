namespace Raven.CodeAnalysis.Documentation;

internal static partial class DocumentationCommentValidator
{
    public static void Analyze(SemanticModel semanticModel, SyntaxNode root, DiagnosticBag diagnostics)
        => Analyze(semanticModel.SyntaxTree.Options ?? new ParseOptions(), root, diagnostics);
}
