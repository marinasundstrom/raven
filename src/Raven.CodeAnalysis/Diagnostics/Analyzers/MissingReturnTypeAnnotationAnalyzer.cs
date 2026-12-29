using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

/// <summary>
/// Reports methods without explicit return type annotations and suggests the inferred type.
/// </summary>
/// <remarks>
/// Making return types explicit helps teams balance the expressiveness of functional-style
/// inference with the clarity and intent often emphasized in object-oriented code.
/// </remarks>
public sealed class MissingReturnTypeAnnotationAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9001";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Return type annotation missing",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Add a return type to '{0}': '{1}'.",
        category: "Typing",
        defaultSeverity: DiagnosticSeverity.Info);

    public override void Initialize(AnalysisContext context) =>
        context.RegisterSyntaxNodeAction(AnalyzeNode, SyntaxKind.MethodDeclaration, SyntaxKind.FunctionStatement);

    private static void AnalyzeNode(SyntaxNodeAnalysisContext context)
    {
        switch (context.Node)
        {
            case MethodDeclarationSyntax { ReturnType: null } method:
                AnalyzeDeclaration(context, method.Identifier, method.Body ?? (SyntaxNode?)method.ExpressionBody);
                break;
            case FunctionStatementSyntax { ReturnType: null } function:
                AnalyzeDeclaration(context, function.Identifier, function.Body ?? (SyntaxNode?)function.ExpressionBody);
                break;
        }
    }

    private static void AnalyzeDeclaration(SyntaxNodeAnalysisContext context, SyntaxToken identifier, SyntaxNode? body)
    {
        if (body is null || context.SemanticModel.GetDeclaredSymbol(context.Node) is not MethodSymbol symbol)
            return;

        var returnType = symbol.ReturnType;
        if (returnType.SpecialType is SpecialType.System_Unit or SpecialType.System_Void &&
            (symbol.IsOverride || !symbol.ExplicitInterfaceImplementations.IsDefaultOrEmpty))
            return;

        if (returnType is ErrorTypeSymbolImplementation)
            return;

        var boundBody = context.SemanticModel.GetBoundNode(body);
        var inferred = ReturnTypeCollector.Infer(boundBody);
        if (inferred is null or ErrorTypeSymbolImplementation ||
            inferred.SpecialType is SpecialType.System_Unit or SpecialType.System_Void)
            return;

        var display = inferred.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        context.ReportDiagnostic(Diagnostic.Create(Descriptor, identifier.GetLocation(), symbol.Name, display));
    }
}
