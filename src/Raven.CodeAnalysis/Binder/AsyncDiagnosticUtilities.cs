using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class AsyncDiagnosticUtilities
{
    internal static void AnalyzeBody(Compilation compilation, DiagnosticBag diagnostics, SyntaxNode bodySyntax,
        SourceMethodSymbol asyncMethod, BoundBlockStatement bound)
    {
        var containsAwait = AsyncLowerer.ContainsAwait(bound) ||
            Compilation.ContainsAwaitExpressionOutsideNestedFunctions(bodySyntax);
        asyncMethod.SetContainsAwait(containsAwait);

        if (containsAwait)
        {
            RefSafetyDiagnosticReporter.ReportLocalsAcrossAwait(bound, diagnostics);
            RefSafetyDiagnosticReporter.ReportParametersAcrossAwait(asyncMethod, diagnostics);
        }
        else if (!(asyncMethod.IsIterator &&
                    AsyncReturnTypeUtilities.TryGetRuntimeIterator(compilation, asyncMethod.ReturnType, out _, out _)))
        {
            ReportLacksAwait(diagnostics, asyncMethod, bodySyntax);
        }
    }

    internal static void ReportLacksAwait(DiagnosticBag diagnostics, MethodSymbol method, SyntaxNode fallback)
    {
        var references = method.DeclaringSyntaxReferences;
        var syntax = references.IsDefaultOrEmpty ? fallback : references[0].GetSyntax();
        var modifiers = syntax switch
        {
            MethodDeclarationSyntax member => member.Modifiers,
            FunctionStatementSyntax function => function.Modifiers,
            AccessorDeclarationSyntax accessor => accessor.Modifiers,
            _ => SyntaxTokenList.Empty,
        };

        diagnostics.ReportAsyncLacksAwait(Describe(method, syntax), GetKeywordLocation(modifiers, syntax));
    }

    private static string Describe(MethodSymbol method, SyntaxNode syntax)
    {
        // Source functions may share the ordinary method representation.
        if (syntax is AccessorDeclarationSyntax accessor)
        {
            var role = accessor.Keyword.Kind == SyntaxKind.GetKeyword ? "getter" : "setter";
            return accessor.Parent?.Parent switch
            {
                PropertyDeclarationSyntax property => $"{role} for '{property.Identifier.ValueText}'",
                IndexerDeclarationSyntax => $"indexer {role}",
                _ => "accessor",
            };
        }

        var kind = syntax switch
        {
            FunctionStatementSyntax { Parent: GlobalStatementSyntax } => "function",
            FunctionStatementSyntax => "local function",
            MethodDeclarationSyntax => "method",
            _ when method.MethodKind == MethodKind.Constructor => "constructor",
            _ => "function",
        };
        var display = method.ToDisplayString(SymbolDisplayFormat.RavenShortErrorMessageFormat);
        return string.IsNullOrWhiteSpace(display) ? kind : $"{kind} '{display}'";
    }

    private static Location GetKeywordLocation(SyntaxTokenList modifiers, SyntaxNode fallback)
    {
        for (var i = 0; i < modifiers.Count; i++)
        {
            var token = modifiers[i];
            if (token.Kind == SyntaxKind.AsyncKeyword && !token.IsMissing)
                return token.GetLocation();
        }

        return fallback.GetLocation();
    }
}
