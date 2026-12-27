using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class SealedHierarchyBinding
{
    internal static PermitsClauseSyntax? GetPermitsClause(TypeDeclarationSyntax declaration)
        => declaration switch
        {
            ClassDeclarationSyntax type => type.PermitsClause,
            RecordDeclarationSyntax record => record.PermitsClause,
            InterfaceDeclarationSyntax contract => contract.PermitsClause,
            _ => null,
        };

    internal static void ResolvePermits(TypeDeclarationSyntax declaration, SourceNamedTypeSymbol root,
        Binder binder, DiagnosticBag diagnostics)
    {
        if (GetPermitsClause(declaration) is not { } clause)
            return;

        var permitted = ImmutableArray.CreateBuilder<NamedTypeSymbol>(clause.Types.Count);
        var seen = new HashSet<NamedTypeSymbol>(SymbolEqualityComparer.Default);
        foreach (var syntax in clause.Types)
        {
            if (!binder.TryBindNamedTypeFromTypeSyntax(syntax, out var type, reportDiagnostics: true) || type is null)
            {
                diagnostics.ReportPermitsTypeNotFound(syntax.ToString(), syntax.GetLocation());
                continue;
            }

            if (!seen.Add(Definition(type)))
            {
                diagnostics.ReportPermitsTypeDuplicate(type.Name, syntax.GetLocation());
                continue;
            }

            permitted.Add(type);
        }

        root.SetPermittedDirectSubtypes(permitted.DrainToImmutable());
    }

    internal static void MergeSameFileSubtypes(
        SourceNamedTypeSymbol root,
        IEnumerable<(TypeDeclarationSyntax Syntax, SourceNamedTypeSymbol Symbol)> candidates)
    {
        if (!root.IsSealedHierarchy || root.HasExplicitPermits)
            return;

        var sealedFile = root.SealedHierarchySourceFile;
        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        var seen = new HashSet<NamedTypeSymbol>(SymbolEqualityComparer.Default);

        foreach (var existing in root.PermittedDirectSubtypes)
        {
            if (seen.Add(existing))
                builder.Add(existing);
        }

        foreach (var (syntax, symbol) in candidates)
        {
            if (ReferenceEquals(symbol, root))
                continue;

            if (!string.Equals(syntax.SyntaxTree?.FilePath, sealedFile, StringComparison.Ordinal))
                continue;

            if (!SealedHierarchyBinding.IsDirectSubtype(root, symbol))
                continue;

            if (seen.Add(symbol))
                builder.Add(symbol);
        }

        root.SetPermittedDirectSubtypes(builder.DrainToImmutable());
    }

    internal static bool IsDirectSubtype(NamedTypeSymbol root, NamedTypeSymbol candidate)
    {
        var definition = Definition(root);
        if (candidate.BaseType is { } parent && SymbolEqualityComparer.Default.Equals(Definition(parent), definition))
            return true;

        foreach (var contract in candidate.Interfaces)
            if (SymbolEqualityComparer.Default.Equals(Definition(contract), definition))
                return true;

        return false;
    }

    internal static void ValidateInheritance(NamedTypeSymbol inherited, NamedTypeSymbol derived,
        BaseTypeDeclarationSyntax declaration, BaseTypeSyntax syntax, DiagnosticBag diagnostics)
    {
        if (Definition(inherited) is not SourceNamedTypeSymbol root)
        {
            diagnostics.ReportCannotInheritFromClosedType(inherited.Name, syntax.GetLocation());
            return;
        }

        if (root.HasExplicitPermits)
        {
            var definition = Definition(derived);
            foreach (var permitted in root.PermittedDirectSubtypes)
                if (SymbolEqualityComparer.Default.Equals(Definition(permitted), definition))
                    return;

            diagnostics.ReportSealedHierarchyInheritanceDeniedNotPermitted(
                declaration.Identifier.ValueText, root.Name, syntax.GetLocation());
        }
        else if (declaration.SyntaxTree?.FilePath != root.SealedHierarchySourceFile)
        {
            diagnostics.ReportSealedHierarchyInheritanceDeniedSameFile(
                declaration.Identifier.ValueText, root.Name, syntax.GetLocation());
        }
    }

    private static NamedTypeSymbol Definition(NamedTypeSymbol type) => type.OriginalDefinition as NamedTypeSymbol ?? type;
}
