using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

/// <summary>
/// Suggests rewriting explicit union-case qualification into target-typed form when the local can carry
/// the explicit type annotation.
/// </summary>
public sealed class PreferTargetTypedUnionCaseAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9010";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Variable infers union case type",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "This binds to '{0}' (a case). If you meant the union, use '{1}'.",
        category: "Typing",
        defaultSeverity: DiagnosticSeverity.Warning);

    public override void Initialize(AnalysisContext context)
    {
        context.RegisterSyntaxNodeAction(AnalyzeLocalDeclaration, SyntaxKind.LocalDeclarationStatement);
    }

    private static void AnalyzeLocalDeclaration(SyntaxNodeAnalysisContext context)
    {
        if (!SuggestionsDiagnosticProperties.IsSuggestionModeEnabled(context.Compilation))
            return;

        if (context.Node is not LocalDeclarationStatementSyntax localDeclaration)
            return;

        if (!TryCreateSuggestion(localDeclaration, context.SemanticModel, out var suggestion))
            return;

        var properties = SuggestionsDiagnosticProperties.CreateRewriteSuggestion(
            suggestion.OriginalStatementText,
            suggestion.RewrittenStatementText);

        var diagnostic = new Diagnostic(
            Descriptor,
            suggestion.Location,
            [suggestion.InferredCaseTypeText, suggestion.UnionTypeText],
            properties: properties);

        context.ReportDiagnostic(diagnostic);
    }

    internal static bool TryCreateSuggestion(
        LocalDeclarationStatementSyntax localDeclaration,
        SemanticModel semanticModel,
        out Suggestion suggestion)
    {
        suggestion = default;

        var declarators = localDeclaration.Declaration.Declarators;
        if (declarators.Count != 1)
            return false;

        var declarator = declarators[0];
        if (declarator.TypeAnnotation is not null || declarator.Initializer is null)
            return false;

        var initializer = declarator.Initializer.Value;
        if (UnionCaseAccess.GetMember(initializer) is not { } member)
            return false;

        if (semanticModel.GetDeclaredSymbol(declarator) is not LocalSymbol local)
            return false;

        var localType = local.Type;
        if (localType is null || localType.TypeKind == TypeKind.Error)
            return false;

        var qualifiedType = semanticModel.GetTypeInfo(member.Expression).Type;
        if (qualifiedType is null || qualifiedType.TypeKind == TypeKind.Error)
            return false;

        var union = qualifiedType.TryGetUnion();
        if (union is null)
            return false;

        var inferredCase = localType.TryGetUnionCase();
        if (inferredCase is null)
            return false;

        if (!SymbolEqualityComparer.Default.Equals(inferredCase.Union, union))
            return false;

        if (!UnionCaseAccess.IsCase(union, member))
            return false;

        var typeText = qualifiedType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var inferredCaseTypeText = localType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var bindingKeyword = localDeclaration.Declaration.BindingKeyword.Text;
        var identifierText = declarator.Identifier.Text;
        var rewritten = $"{bindingKeyword} {identifierText}: {typeText} = {UnionCaseAccess.Rewrite(initializer, member)}";

        if (localDeclaration.TerminatorToken.Kind == SyntaxKind.SemicolonToken)
            rewritten += localDeclaration.TerminatorToken.Text;

        var original = localDeclaration.ToString().TrimEnd();
        if (string.Equals(original, rewritten, StringComparison.Ordinal))
            return false;

        suggestion = new Suggestion(member.Expression.GetLocation(), original, rewritten, inferredCaseTypeText, typeText);
        return true;
    }

    internal readonly record struct Suggestion(
        Location Location,
        string OriginalStatementText,
        string RewrittenStatementText,
        string InferredCaseTypeText,
        string UnionTypeText);
}
