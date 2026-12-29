using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class RedundantAccessorDeclarationAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9020";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Remove redundant accessor declarations",
        description: null,
        helpLinkUri: string.Empty,
        category: "Style",
        messageFormat: "Accessor list is redundant for '{0}'.",
        defaultSeverity: DiagnosticSeverity.Info);

    public override void Initialize(AnalysisContext context) =>
        context.RegisterSyntaxNodeAction(AnalyzeDeclaration, SyntaxKind.PropertyDeclaration, SyntaxKind.IndexerDeclaration);

    private static void AnalyzeDeclaration(SyntaxNodeAnalysisContext context)
    {
        switch (context.Node)
        {
            case PropertyDeclarationSyntax { AccessorList: { } list } property when IsRedundant(property.BindingKeyword.Kind, list):
                context.ReportDiagnostic(Diagnostic.Create(Descriptor, list.GetLocation(), property.Identifier.ValueText));
                break;
            case IndexerDeclarationSyntax { AccessorList: { } list } indexer when IsRedundant(indexer.BindingKeyword.Kind, list):
                context.ReportDiagnostic(Diagnostic.Create(Descriptor, list.GetLocation(), "indexer"));
                break;
        }
    }

    internal static bool IsRedundant(SyntaxKind binding, AccessorListSyntax list)
    {
        if (list.IsMissing || list.OpenBraceToken.IsMissing || list.CloseBraceToken.IsMissing)
            return false;

        var accessors = list.Accessors;
        if (binding == SyntaxKind.ValKeyword)
        {
            if (accessors.Count != 1 || !IsPlain(accessors[0], SyntaxKind.GetAccessorDeclaration))
                return false;
        }
        else if (binding == SyntaxKind.VarKeyword && accessors.Count == 2)
        {
            var first = accessors[0];
            var second = accessors[1];
            if (first.Kind == SyntaxKind.SetAccessorDeclaration)
                (first, second) = (second, first);

            if (!IsPlain(first, SyntaxKind.GetAccessorDeclaration) || !IsPlain(second, SyntaxKind.SetAccessorDeclaration))
                return false;
        }
        else
        {
            return false;
        }

        // Neither comments nor directives can be preserved by deleting the span.
        if (list.SyntaxTree is not { } tree)
            return false;

        var text = tree.GetText();
        var span = list.Span;
        for (var i = span.Start; i < span.End; i++)
        {
            if (text[i] is '/' or '#')
                return false;
        }

        return true;
    }

    private static bool IsPlain(AccessorDeclarationSyntax accessor, SyntaxKind kind) =>
        accessor.Kind == kind && !accessor.IsMissing && !accessor.Keyword.IsMissing &&
        accessor.AttributeLists.Count == 0 && accessor.Modifiers.Count == 0 &&
        accessor.Body is null && accessor.ExpressionBody is null;
}
