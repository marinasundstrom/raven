using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class NonNullDeclarationsAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9012";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Optional/Result over nullable types",
        description: "Nullable types are allowed, but Optional/Result usually makes absence and failure clearer.",
        helpLinkUri: string.Empty,
        messageFormat: "Use '{0}' instead of '{1}'.",
        category: "Typing",
        defaultSeverity: DiagnosticSeverity.Info);

    public override void Initialize(AnalysisContext context) =>
        context.RegisterSyntaxNodeAction(AnalyzeDeclaration,
            SyntaxKind.TypeAnnotationClause, SyntaxKind.ArrowTypeClause, SyntaxKind.CatchClause);

    private static void AnalyzeDeclaration(SyntaxNodeAnalysisContext context)
    {
        var syntax = context.Node switch
        {
            TypeAnnotationClauseSyntax annotation when IsDeclarationAnnotation(annotation.Parent) => annotation.Type,
            ArrowTypeClauseSyntax arrow when arrow.Parent is FunctionStatementSyntax or MethodDeclarationSyntax
                or DelegateDeclarationSyntax or OperatorDeclarationSyntax or ConversionOperatorDeclarationSyntax => arrow.Type,
            CatchClauseSyntax clause => GetCatchType(clause.Pattern),
            _ => null
        };
        if (syntax is null)
            return;

        var type = context.SemanticModel.GetTypeInfo(syntax).Type;
        if (type is null || !type.IsNullable || type.TypeKind == TypeKind.Error)
            return;

        var payload = type;
        while (payload.IsNullable)
        {
            var underlying = payload.GetNonNullableType();
            if (ReferenceEquals(underlying, payload))
                return;
            payload = underlying;
        }

        if (payload.TypeKind is TypeKind.Null or TypeKind.Error)
            return;

        context.ReportDiagnostic(Diagnostic.Create(Descriptor, syntax.GetLocation(),
            $"Optional<{FormatType(payload)}>", FormatType(type)));
    }

    // Event handlers can have no subscribers. Lambda parameters follow their delegate.
    private static bool IsDeclarationAnnotation(SyntaxNode? parent) =>
        parent switch
        {
            ParameterSyntax parameter => parameter.FirstAncestorOrSelf<FunctionExpressionSyntax>() is null,
            VariableDeclaratorSyntax or PropertyDeclarationSyntax or IndexerDeclarationSyntax or TypedVariableDesignationSyntax => true,
            _ => false
        };

    private static TypeSyntax? GetCatchType(PatternSyntax? pattern)
    {
        while (pattern is GuardedPatternSyntax guarded)
            pattern = guarded.Pattern;
        return (pattern as DeclarationPatternSyntax)?.Type;
    }

    private static string FormatType(TypeSymbol type) =>
        type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
}
