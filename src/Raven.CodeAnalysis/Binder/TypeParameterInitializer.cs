using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class TypeParameterInitializer
{
    internal static void InitializeTypeParameters(SourceNamedTypeSymbol typeSymbol, TypeParameterListSyntax? typeParameterList,
        SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses)
    {
        if (typeParameterList is { Parameters.Count: > 0 })
            typeSymbol.SetTypeParameters(Create(typeSymbol, typeSymbol, typeParameterList, constraintClauses, null));
    }

    public static void InitializeLambdaTypeParameters(SourceLambdaSymbol lambdaSymbol, NamedTypeSymbol containingType,
        TypeParameterListSyntax? typeParameterList, SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses,
        SyntaxTree syntaxTree, DiagnosticBag? diagnostics = null)
    {
        ReportUnknownConstraintClauseTypeParameters(typeParameterList, constraintClauses, diagnostics);
        if (typeParameterList is { Parameters.Count: > 0 })
            lambdaSymbol.SetTypeParameters(Create(lambdaSymbol, containingType, typeParameterList, constraintClauses, syntaxTree));
    }

    public static void InitializeMethodTypeParameters(SourceMethodSymbol methodSymbol, NamedTypeSymbol containingType,
        TypeParameterListSyntax? typeParameterList, SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses,
        SyntaxTree? syntaxTree, DiagnosticBag? diagnostics = null, ImmutableArray<TypeParameterSymbol> receiverParameters = default)
    {
        ReportUnknownConstraintClauseTypeParameters(typeParameterList, constraintClauses, diagnostics);
        if (typeParameterList is { Parameters.Count: > 0 } || !receiverParameters.IsDefaultOrEmpty)
            methodSymbol.SetTypeParameters(Create(methodSymbol, containingType, typeParameterList, constraintClauses, syntaxTree, receiverParameters));
    }

    public static void InitializeMacroTypeParameters(SourceMacroSymbol macroSymbol, TypeParameterListSyntax? typeParameterList,
        SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses, SyntaxTree syntaxTree, DiagnosticBag? diagnostics = null)
    {
        ReportUnknownConstraintClauseTypeParameters(typeParameterList, constraintClauses, diagnostics);
        if (typeParameterList is { Parameters.Count: > 0 })
            macroSymbol.SetTypeParameters(Create(macroSymbol.DefinitionType, macroSymbol.DefinitionType, typeParameterList, constraintClauses, syntaxTree));
    }

    internal static ImmutableArray<TypeParameterSymbol> CreateReceiverParameters(SourceMethodSymbol owner, NamedTypeSymbol containingType)
        => Create(owner, containingType, null, default, null, containingType.TypeParameters);

    private static ImmutableArray<TypeParameterSymbol> Create(Symbol owner, NamedTypeSymbol containingType,
        TypeParameterListSyntax? list, SyntaxList<TypeParameterConstraintClauseSyntax> clauses, SyntaxTree? syntaxTree,
        ImmutableArray<TypeParameterSymbol> receiverParameters = default)
    {
        var parameters = list?.Parameters ?? default;
        var prefix = receiverParameters.IsDefaultOrEmpty ? 0 : receiverParameters.Length;
        var builder = ImmutableArray.CreateBuilder<TypeParameterSymbol>(prefix + parameters.Count);
        for (var i = 0; i < prefix; i++)
        {
            if (receiverParameters[i] is not SourceTypeParameterSymbol source)
                continue;

            var clone = new SourceTypeParameterSymbol(source.Name, owner, containingType, owner.ContainingNamespace,
                source.Locations.ToArray(), source.DeclaringSyntaxReferences.ToArray(), builder.Count,
                source.ConstraintKind, source.ConstraintTypeReferences, source.Variance);
            if (source.HasResolvedConstraintTypes)
                clone.SetConstraintTypes(source.ConstraintTypes);
            builder.Add(clone);
        }

        // Index only when both sides have multiple entries. Most declarations need no map.
        var index = clauses.Count > 1 && parameters.Count > 1
            ? clauses.ToLookup(static clause => clause.TypeParameter.Identifier.ValueText, StringComparer.Ordinal)
            : null;

        foreach (var parameter in parameters)
        {
            var identifier = parameter.Identifier;
            var name = identifier.ValueText;
            var (kind, references) = TypeParameterConstraintAnalyzer.AnalyzeInline(parameter);
            if (clauses.Count > 0)
            {
                IEnumerable<TypeParameterConstraintClauseSyntax> matches = index is null ? clauses : index[name];
                foreach (var clause in matches)
                {
                    if (index is null && clause.TypeParameter.Identifier.ValueText != name)
                        continue;

                    var (additional, constraints) = TypeParameterConstraintAnalyzer.AnalyzeClause(clause);
                    kind |= additional;
                    references = references.AddRange(constraints);
                }
            }

            var variance = parameter.VarianceKeyword.Kind switch
            {
                SyntaxKind.OutKeyword => VarianceKind.Out,
                SyntaxKind.InKeyword => VarianceKind.In,
                _ => VarianceKind.None
            };
            var location = syntaxTree?.GetLocation(identifier.Span) ?? parameter.GetLocation();
            builder.Add(new SourceTypeParameterSymbol(name, owner, containingType, owner.ContainingNamespace,
                [location], [parameter.GetReference()], builder.Count, kind, references, variance));
        }

        return builder.DrainToImmutable();
    }

    internal static void ReportUnknownConstraintClauseTypeParameters(TypeParameterListSyntax? typeParameterList,
        SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses, DiagnosticBag? diagnostics)
    {
        if (diagnostics is null || constraintClauses.Count == 0)
            return;

        var declared = new HashSet<string>(StringComparer.Ordinal);
        if (typeParameterList is not null)
            foreach (var parameter in typeParameterList.Parameters)
                declared.Add(parameter.Identifier.ValueText);

        foreach (var clause in constraintClauses)
        {
            var name = clause.TypeParameter.Identifier.ValueText;
            if (!declared.Contains(name))
                diagnostics.ReportUnknownTypeParameterInConstraintClause(name, clause.TypeParameter.GetLocation());
        }
    }
}
