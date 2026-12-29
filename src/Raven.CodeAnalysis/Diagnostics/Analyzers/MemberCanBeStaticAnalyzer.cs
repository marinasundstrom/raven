using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class MemberCanBeStaticAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9017";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Member can be static",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Method '{0}' does not access instance data and can be static.",
        category: "Design",
        defaultSeverity: DiagnosticSeverity.Info);

    public override void Initialize(AnalysisContext context)
    {
        context.RegisterSyntaxNodeAction(AnalyzeMethod, SyntaxKind.MethodDeclaration);
    }

    private static void AnalyzeMethod(SyntaxNodeAnalysisContext context)
    {
        if (context.Node is not MethodDeclarationSyntax methodDecl)
            return;

        if (context.SemanticModel.GetDeclaredSymbol(methodDecl) is not MethodSymbol methodSymbol)
            return;

        if (!CanBeStatic(methodDecl, methodSymbol))
            return;

        if (UsesInstanceState(methodDecl, methodSymbol, context.SemanticModel))
            return;

        context.ReportDiagnostic(Diagnostic.Create(
            Descriptor,
            methodDecl.Identifier.GetLocation(),
            methodSymbol.Name));
    }

    private static bool CanBeStatic(MethodDeclarationSyntax methodDecl, MethodSymbol methodSymbol)
    {
        return (methodDecl.Body is not null || methodDecl.ExpressionBody is not null) &&
            !methodSymbol.IsStatic && !methodSymbol.IsAbstract && !methodSymbol.IsExtern &&
            methodSymbol.MethodKind == MethodKind.Ordinary &&
            methodSymbol.ContainingType is { TypeKind: TypeKind.Class or TypeKind.Struct, IsStatic: false } &&
            !AnalyzerContractFacts.IsContractMethod(methodSymbol);
    }

    private static bool UsesInstanceState(
        MethodDeclarationSyntax methodDecl,
        MethodSymbol methodSymbol,
        SemanticModel semanticModel)
    {
        var body = (SyntaxNode?)methodDecl.Body ?? methodDecl.ExpressionBody?.Expression;
        if (body is null)
            return false;

        var owner = methodSymbol.ContainingType;
        foreach (var node in body.DescendantNodesAndSelf())
        {
            if (node is SelfExpressionSyntax or BaseExpressionSyntax)
                return true;

            // For an explicit receiver, inspect the receiver itself, not the selected member.
            if (node is not SimpleNameSyntax name ||
                name.Parent is MemberAccessExpressionSyntax access && access.Name.Span == name.Span ||
                name.Parent is MemberBindingExpressionSyntax)
                continue;

            var referenced = (semanticModel.TryLookupVisibleValueSymbol(name) ??
                semanticModel.GetSymbolInfo(name).Symbol)?.UnderlyingSymbol;
            if (referenced is null || referenced.IsStatic)
                continue;

            if (referenced is ParameterSymbol parameter && IsPrimaryConstructorParameterOfContainingType(parameter, owner))
                return true;

            if (referenced.Kind is not (SymbolKind.Field or SymbolKind.Property or SymbolKind.Event or SymbolKind.Method) ||
                referenced.ContainingType is not { } declaringType ||
                SymbolEqualityComparer.Default.Equals(referenced, methodSymbol))
                continue;

            if (SymbolEqualityComparer.Default.Equals(declaringType, owner) || owner.IsDerivedFrom(declaringType))
                return true;
        }

        return false;
    }

    private static bool IsPrimaryConstructorParameterOfContainingType(
        ParameterSymbol parameterSymbol,
        NamedTypeSymbol? containingType)
    {
        if (containingType is null)
            return false;

        if (parameterSymbol.ContainingSymbol is not MethodSymbol methodSymbol ||
            methodSymbol.MethodKind != MethodKind.Constructor)
        {
            return false;
        }

        if (!SymbolEqualityComparer.Default.Equals(methodSymbol.ContainingType, containingType))
            return false;

        foreach (var syntaxReference in methodSymbol.DeclaringSyntaxReferences)
        {
            if (syntaxReference.GetSyntax() is TypeDeclarationSyntax { ParameterList: not null })
                return true;
        }

        return false;
    }
}
