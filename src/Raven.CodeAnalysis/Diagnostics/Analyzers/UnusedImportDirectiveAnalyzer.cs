using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class UnusedImportDirectiveAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9031";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Import directive is unused",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Import directive '{0}' is unused within this scope.",
        category: "Usage",
        defaultSeverity: DiagnosticSeverity.Hidden);

    public override ImmutableArray<DiagnosticDescriptor> SupportedDiagnostics => [Descriptor];

    public override void Initialize(AnalysisContext context)
    {
        context.EnableConcurrentExecution();

        context.RegisterSyntaxTreeAction(AnalyzeSyntaxTree);
    }

    private static void AnalyzeSyntaxTree(SyntaxTreeAnalysisContext context)
    {
        var compilationUnit = context.SyntaxTree.GetRoot(context.CancellationToken);
        if (context.SyntaxTree.GetDiagnostics(context.CancellationToken).Any(static d => d.Severity == DiagnosticSeverity.Error))
            return;

        var model = context.Compilation.GetSemanticModel(context.SyntaxTree);
        AnalyzeImportScope(context, model, compilationUnit, compilationUnit.Imports);
        foreach (var declaration in compilationUnit.DescendantNodes().OfType<BaseNamespaceDeclarationSyntax>())
            AnalyzeImportScope(context, model, declaration, declaration.Imports);
    }

    private static void AnalyzeImportScope(SyntaxTreeAnalysisContext context, SemanticModel model,
        SyntaxNode scope, SyntaxList<ImportDirectiveSyntax> imports)
    {
        ScopeUsageFacts? usage = null;
        var token = context.CancellationToken;
        foreach (var directive in imports)
        {
            token.ThrowIfCancellationRequested();
            if (directive.Name is not QualifiedNameSyntax { Right: WildcardNameSyntax } wildcard)
                continue;

            var name = wildcard.Left.ToString();
            if (!NamespaceImportFacts.Exists(context.Compilation, name))
                continue;

            usage ??= CollectScopeUsageFacts(model, scope, token);
            if (!usage.Uses(context.Compilation, name))
                context.ReportDiagnostic(Diagnostic.Create(Descriptor, wildcard.GetLocation(), name));
        }
    }

    private static ScopeUsageFacts CollectScopeUsageFacts(SemanticModel model, SyntaxNode scope, CancellationToken token)
    {
        var usage = new ScopeUsageFacts();
        foreach (var node in scope.DescendantNodes())
        {
            token.ThrowIfCancellationRequested();
            try
            {
                if (node is InvocationExpressionSyntax { Expression: MemberAccessExpressionSyntax access } call)
                {
                    if (model.GetSymbolInfo(call, token).Symbol is MethodSymbol { IsExtensionMethod: true } method &&
                        model.GetSymbolInfo(access.Expression, token).Symbol is not TypeSymbol)
                        usage.AddSymbol(method);
                    continue;
                }

                if (node is not SimpleNameSyntax name || !IsReferenceCandidate(name))
                    continue;

                var symbol = model.GetSymbolInfo(name, token).Symbol;
                // A namespace function can bind its qualifier to the synthesized container.
                if (symbol is null or NamespaceSymbol or SynthesizedNamespaceMembersClassSymbol)
                {
                    usage.SyntaxNames.Add(name.Identifier.ValueText);
                    continue;
                }

                if (name.Parent is QualifiedNameSyntax)
                    usage.SyntaxNames.Add(name.Identifier.ValueText);
                usage.AddSymbol(symbol);
            }
            catch (NotSupportedException)
            {
                // Incomplete expressions may not have a supported symbol query.
            }
        }
        return usage;
    }

    private static bool IsReferenceCandidate(SimpleNameSyntax name)
    {
        // Descendant traversal can return a different wrapper for the same child.
        if (name.Parent is QualifiedNameSyntax qualified && qualified.Left.Span.Start != name.Span.Start ||
            name.Parent is MemberAccessExpressionSyntax access && access.Expression.Span.Start != name.Span.Start)
            return false;

        for (var parent = name.Parent; parent is not null; parent = parent.Parent)
        {
            if (parent is ImportDirectiveSyntax or AliasDirectiveSyntax)
                return false;
            if (parent is BaseNamespaceDeclarationSyntax declaration)
                return name.Span.Start >= declaration.Name.Span.End;
        }
        return true;
    }

    private sealed class ScopeUsageFacts
    {
        public HashSet<string> SyntaxNames { get; } = new(StringComparer.Ordinal);
        private readonly HashSet<string> _namespaces = new(StringComparer.Ordinal);

        public void AddSymbol(Symbol symbol)
        {
            var ns = symbol.UnderlyingSymbol.ContainingNamespace;
            if (ns?.ToMetadataName() is { Length: > 0 } name)
                _namespaces.Add(name);
        }

        public bool Uses(Compilation compilation, string importName)
        {
            if (_namespaces.Contains(importName))
                return true;

            foreach (var name in _namespaces)
            {
                if (name.Length > importName.Length && name[importName.Length] == '.' &&
                    name.StartsWith(importName, StringComparison.Ordinal))
                    return true;
            }

            foreach (var name in SyntaxNames)
            {
                if (NamespaceImportFacts.Exists(compilation, importName + "." + name))
                    return true;
            }
            return false;
        }
    }
}
