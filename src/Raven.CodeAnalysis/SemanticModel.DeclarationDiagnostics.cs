using System;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private void AnalyzeIndexerAndUnionDiagnostics(SyntaxNode root, ImmutableArray<Diagnostic>.Builder diagnostics,
        bool declarationsAreComplete, CancellationToken cancellationToken)
    {
        foreach (var node in root.DescendantNodes())
        {
            switch (node)
            {
                case IndexerDeclarationSyntax indexer:
                    cancellationToken.ThrowIfCancellationRequested();
                    AnalyzeIndexerDeclarationDiagnostics(indexer, diagnostics, cancellationToken);
                    break;
                case UnionDeclarationSyntax declaration:
                    cancellationToken.ThrowIfCancellationRequested();
                    if (TryGetUnionSymbol(declaration, out var symbol))
                        AnalyzeUnionVariantCardinalityDiagnostics(declaration, symbol, diagnostics, declarationsAreComplete);
                    break;
            }
        }
    }

    private void AnalyzeIndexerDeclarationDiagnostics(IndexerDeclarationSyntax indexer,
        ImmutableArray<Diagnostic>.Builder diagnostics, CancellationToken cancellationToken)
    {
        foreach (var parameter in indexer.ParameterList.Parameters)
        {
            cancellationToken.ThrowIfCancellationRequested();
            var identifier = parameter.Identifier;
            if (parameter.TypeAnnotation is null)
                diagnostics.Add(Diagnostic.Create(CompilerDiagnostics.ParameterTypeAnnotationRequired,
                    identifier.GetLocation(), identifier.ValueText));

            var keyword = parameter.BindingKeyword;
            if (keyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
                diagnostics.Add(Diagnostic.Create(CompilerDiagnostics.ParameterBindingKeywordNotAllowed,
                    keyword.GetLocation(), keyword.Text, identifier.ValueText));
        }

        if (indexer.AccessorList is not { } list || !list.Accessors.Any(static accessor =>
                accessor.Kind == SyntaxKind.GetAccessorDeclaration &&
                accessor.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.AsyncKeyword)))
            return;

        var syntax = indexer.Type.Type;
        var type = GetBinderForIncrementalSemanticQuery(syntax).BindTypeSyntaxAndReport(syntax);
        if (AsyncReturnTypeUtilities.IsValidAsyncReturnType(type, allowErrorType: false))
            return;

        var location = syntax.GetLocation();
        if (type.TypeKind == TypeKind.Error && syntax is IdentifierNameSyntax name)
            diagnostics.Add(Diagnostic.Create(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext,
                location, name.Identifier.ValueText));

        var display = type.TypeKind == TypeKind.Error
            ? syntax.ToString()
            : type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var suggestion = AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(Compilation, type);
        diagnostics.Add(Diagnostic.Create(CompilerDiagnostics.AsyncReturnTypeMustBeTaskLike, location, display, suggestion));
    }

    private void AnalyzeUnionVariantCardinalityDiagnostics(UnionDeclarationSyntax declaration, SourceUnionSymbol symbol,
        ImmutableArray<Diagnostic>.Builder diagnostics, bool declarationsAreComplete)
    {
        var references = symbol.DeclaringSyntaxReferences;
        if (references.IsDefaultOrEmpty)
            return;

        var parenthesized = declaration.MemberTypes is not null;
        var hasMacros = false;
        var count = 0;
        var order = -1;
        foreach (var reference in references)
        {
            // A partial union reports once, on its first part in compilation order.
            if (reference.SyntaxTree == declaration.SyntaxTree)
            {
                if (reference.Span.Start < declaration.Span.Start)
                    return;
            }
            else
            {
                if (order < 0)
                    order = UnionTreeOrder(declaration.SyntaxTree);
                if (UnionTreeOrder(reference.SyntaxTree) < order)
                    return;
            }

            if (hasMacros)
                continue;

            var part = reference.SyntaxTree == declaration.SyntaxTree && reference.Span == declaration.Span
                ? declaration
                : reference.GetSyntax() as UnionDeclarationSyntax;
            if (part is null)
                continue;

            hasMacros = part.AttributeLists.Count > 0 && part.AttributeLists.Any(static list => list.Attributes.Any(static attribute => attribute.IsMacroAttribute()));
            if (hasMacros)
            {
                if (!declarationsAreComplete)
                    return;
                continue;
            }

            if (parenthesized)
                count += part.MemberTypes?.Types.Count ?? 0;
            else if (count == 0 && part.Members.Any(static member => member is CaseDeclarationSyntax))
                count = 1;
        }

        if (hasMacros)
        {
            count = symbol.Variants.Length;
            if (TryGetMacroReplacementSyntax(declaration, out var replacement) && replacement is UnionDeclarationSyntax shape)
                parenthesized = shape.MemberTypes is not null;
        }

        if (parenthesized && count < 2)
            diagnostics.Add(Diagnostic.Create(CompilerDiagnostics.ParenthesizedUnionRequiresTwoVariants,
                declaration.MemberTypes?.GetLocation() ?? declaration.Identifier.GetLocation(), symbol.Name));
        else if (!parenthesized && count == 0)
            diagnostics.Add(Diagnostic.Create(CompilerDiagnostics.UnionRequiresCase, declaration.Identifier.GetLocation(), symbol.Name));
    }

    private int UnionTreeOrder(SyntaxTree? tree)
    {
        if (tree is null)
            return int.MaxValue;

        var trees = Compilation.SyntaxTrees;
        var index = Array.IndexOf(trees, tree);
        if (index >= 0)
            return index;

        var macros = Compilation.MacroSyntaxTrees;
        var macroIndex = Array.IndexOf(macros, tree);
        return macroIndex >= 0 ? trees.Length + macroIndex : int.MaxValue;
    }
}
