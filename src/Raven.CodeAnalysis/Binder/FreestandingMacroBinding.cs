using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface FreestandingMacroServices
{
    Binder Scope { get; }
    FreestandingMacroExpansionResult? Expand(FreestandingMacroExpressionSyntax syntax);
    BoundExpression BindReplacement(ExpressionSyntax syntax, TypeSymbol? target);
    bool Accepts(TypeSymbol target, TypeSymbol source);
    void Remember(SyntaxNode syntax, BoundNode bound);
}

internal static class FreestandingMacroBinding
{
    private static readonly DiagnosticDescriptor s_resultTypeMismatch = DiagnosticDescriptor.Create(
        "RAVM023",
        "Macro expression result type mismatch",
        "",
        "",
        "Macro '{0}' promises an expression compatible with '{1}', but its expansion has type '{2}'.",
        "compiler",
        DiagnosticSeverity.Error,
        true);

    internal static BoundExpression Expression(FreestandingMacroServices host, FreestandingMacroExpressionSyntax syntax, TypeSymbol? target)
    {
        var scope = host.Scope;
        if (syntax.Name is SimpleNameSyntax name && scope.LookupSymbol(name.Identifier.ValueText) is LocalSymbol or ParameterSymbol)
        {
            scope.Diagnostics.ReportInvalidInvocation(name.GetLocation());
            return scope.Compilation.BoundNodeFactory.ErrorExpression(reason: BoundExpressionReason.NotFound);
        }

        var expansion = host.Expand(syntax);
        if (expansion?.Expression is not { } replacement)
            return scope.Compilation.BoundNodeFactory.ErrorExpression(reason: BoundExpressionReason.NotFound);

        scope.RequiredSemanticModel.RegisterMacroReplacementSyntaxTree(syntax, replacement);
        var promised = expansion.ExpressionResultType is { } runtimeType
            ? MacroExpressionTypeFacts.ResolveConstraint(scope.Compilation, runtimeType)
            : null;
        var bound = host.BindReplacement(replacement, promised ?? target);
        if (promised is not null && bound.Type is { } actual && !host.Accepts(promised, actual))
        {
            scope.Diagnostics.Report(Diagnostic.Create(
                s_resultTypeMismatch, syntax.Name.GetLocation(), syntax.Name.ToString(),
                promised.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat),
                actual.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat)));
            bound = new BoundErrorExpression(promised, bound.Symbol, BoundExpressionReason.OtherError);
        }

        host.Remember(replacement, bound);
        return bound;
    }

    internal static BoundStatement Statement(FreestandingMacroServices host, FreestandingMacroExpressionSyntax syntax)
    {
        var scope = host.Scope;
        if (host.Expand(syntax)?.Statement is not { } replacement)
            return new BoundExpressionStatement(scope.Compilation.BoundNodeFactory.ErrorExpression(reason: BoundExpressionReason.NotFound));

        scope.RequiredSemanticModel.RegisterMacroReplacementSyntaxTree(syntax, replacement);
        var bound = scope.BindStatement(replacement);
        host.Remember(replacement, bound);
        return bound;
    }
}
