using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class TypeParameterInitializer
{
    public static void InitializeLambdaTypeParameters(
        SourceLambdaSymbol lambdaSymbol,
        INamedTypeSymbol containingType,
        TypeParameterListSyntax? typeParameterList,
        SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses,
        SyntaxTree syntaxTree,
        DiagnosticBag? diagnostics = null)
    {
        ReportUnknownConstraintClauseTypeParameters(typeParameterList, constraintClauses, diagnostics);

        if (typeParameterList is null || typeParameterList.Parameters.Count == 0)
            return;

        Dictionary<string, List<TypeParameterConstraintClauseSyntax>>? clausesByName = null;
        if (constraintClauses.Count > 0)
        {
            clausesByName = new(StringComparer.Ordinal);

            foreach (var clause in constraintClauses)
            {
                var name = clause.TypeParameter.Identifier.ValueText;

                if (!clausesByName.TryGetValue(name, out var list))
                    clausesByName[name] = list = new List<TypeParameterConstraintClauseSyntax>();

                list.Add(clause);
            }
        }

        var builder = ImmutableArray.CreateBuilder<ITypeParameterSymbol>(typeParameterList.Parameters.Count);
        int ordinal = 0;

        foreach (var parameter in typeParameterList.Parameters)
        {
            var identifier = parameter.Identifier;
            var location = syntaxTree.GetLocation(identifier.Span);
            var reference = parameter.GetReference();

            var (inlineKind, inlineRefs) = TypeParameterConstraintAnalyzer.AnalyzeInline(parameter);

            var clauseKind = TypeParameterConstraintKind.None;
            var clauseRefsBuilder = ImmutableArray.CreateBuilder<SyntaxReference>();

            if (clausesByName is not null &&
                clausesByName.TryGetValue(identifier.ValueText, out var matchingClauses))
            {
                foreach (var clause in matchingClauses)
                {
                    var (k, refs) = TypeParameterConstraintAnalyzer.AnalyzeClause(clause);
                    clauseKind |= k;
                    clauseRefsBuilder.AddRange(refs);
                }
            }

            var mergedKind = inlineKind | clauseKind;
            var mergedRefs = inlineRefs.AddRange(clauseRefsBuilder.ToImmutable());
            var variance = GetDeclaredVariance(parameter);

            builder.Add(new SourceTypeParameterSymbol(
                identifier.ValueText,
                lambdaSymbol,
                containingType,
                lambdaSymbol.ContainingNamespace,
                [location],
                [reference],
                ordinal++,
                mergedKind,
                mergedRefs,
                variance));
        }

        lambdaSymbol.SetTypeParameters(builder);
    }

    public static void InitializeMethodTypeParameters(
        SourceMethodSymbol methodSymbol,
        INamedTypeSymbol containingType, // container used as "declaring type context" in your symbols
        TypeParameterListSyntax? typeParameterList,
        SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses,
        SyntaxTree syntaxTree,
        DiagnosticBag? diagnostics = null)
    {
        ReportUnknownConstraintClauseTypeParameters(typeParameterList, constraintClauses, diagnostics);

        if (typeParameterList is null || typeParameterList.Parameters.Count == 0)
            return;

        Dictionary<string, List<TypeParameterConstraintClauseSyntax>>? clausesByName = null;
        if (constraintClauses.Count > 0)
        {
            clausesByName = new(StringComparer.Ordinal);

            foreach (var clause in constraintClauses)
            {
                var name = clause.TypeParameter.Identifier.ValueText;

                if (!clausesByName.TryGetValue(name, out var list))
                    clausesByName[name] = list = new List<TypeParameterConstraintClauseSyntax>();

                list.Add(clause);
            }
        }

        var builder = ImmutableArray.CreateBuilder<ITypeParameterSymbol>(typeParameterList.Parameters.Count);
        int ordinal = 0;

        foreach (var parameter in typeParameterList.Parameters)
        {
            var identifier = parameter.Identifier;
            var location = syntaxTree.GetLocation(identifier.Span);
            var reference = parameter.GetReference();

            var (inlineKind, inlineRefs) = TypeParameterConstraintAnalyzer.AnalyzeInline(parameter);

            var clauseKind = TypeParameterConstraintKind.None;
            var clauseRefsBuilder = ImmutableArray.CreateBuilder<SyntaxReference>();

            if (clausesByName is not null &&
                clausesByName.TryGetValue(identifier.ValueText, out var matchingClauses))
            {
                foreach (var clause in matchingClauses)
                {
                    var (k, refs) = TypeParameterConstraintAnalyzer.AnalyzeClause(clause);
                    clauseKind |= k;
                    clauseRefsBuilder.AddRange(refs);
                }
            }

            var mergedKind = inlineKind | clauseKind;
            var mergedRefs = inlineRefs.AddRange(clauseRefsBuilder.ToImmutable());

            var variance = GetDeclaredVariance(parameter);

            builder.Add(new SourceTypeParameterSymbol(
                identifier.ValueText,
                methodSymbol,
                containingType,
                methodSymbol.ContainingNamespace,
                [location],
                [reference],
                ordinal++,
                mergedKind,
                mergedRefs,
                variance));
        }

        if (typeParameterList.Parent is FunctionStatementSyntax
            && methodSymbol.ContainingAssembly is SourceAssemblySymbol assembly && assembly.Compilation.HasNativeSelfContract)
        {
            foreach (var receiver in builder.OfType<SourceTypeParameterSymbol>().ToArray())
                AddAssociatedBounds(receiver, builder, assembly.Compilation);
        }

        methodSymbol.SetTypeParameters(builder);
    }

    // Only the native interface encodes Self independently of its associated slot.
    private static void AddAssociatedBounds(SourceTypeParameterSymbol receiver,
        ImmutableArray<ITypeParameterSymbol>.Builder parameters, Compilation compilation)
    {
        foreach (var reference in receiver.ConstraintTypeReferences)
        {
            if (reference.GetSyntax() is not NameSyntax name ||
                name is not (IdentifierNameSyntax or QualifiedNameSyntax { Right: IdentifierNameSyntax }))
                continue;
            var metadataName = string.Concat(name.DescendantTokens().Select(t => t.ValueText));
            var owners = compilation.ReferencedAssemblySymbols.Prepend(compilation.Assembly).SelectMany(a => new[] { a.GetTypeByMetadataName(metadataName + "`1"), a.GetTypeByMetadataName(metadataName + "`2") })
                .OfType<INamedTypeSymbol>().Where(t => t.TypeKind == TypeKind.Interface && !AssociatedTypeBinding.DeclarationNames(t).IsEmpty).Take(2).ToArray();
            if (owners is not [var owner])
                continue;
            var witnesses = new List<ITypeSymbol>();
            foreach (var member in AssociatedTypeBinding.DeclarationNames(owner))
            {
                var witnessName = $"__{receiver.Name}_{parameters.Count}_{member}";
                while (parameters.Any(p => p.Name == witnessName))
                    witnessName += "_";
                var witness = new SourceTypeParameterSymbol(witnessName,
                    receiver.ContainingSymbol!, receiver.ContainingType, receiver.ContainingNamespace,
                    [name.GetLocation()], [], parameters.Count, TypeParameterConstraintKind.None, [], VarianceKind.None);
                parameters.Add(witness);
                witnesses.Add(witness);
            }
            var view = owner.Construct(witnesses.ToArray());
            receiver.AssociatedBounds = receiver.AssociatedBounds.Add(reference, (INamedTypeSymbol)view);
        }
    }

    public static void InitializeMacroTypeParameters(
        SourceMacroSymbol macroSymbol,
        TypeParameterListSyntax? typeParameterList,
        SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses,
        SyntaxTree syntaxTree,
        DiagnosticBag? diagnostics = null)
    {
        ReportUnknownConstraintClauseTypeParameters(typeParameterList, constraintClauses, diagnostics);

        if (typeParameterList is null || typeParameterList.Parameters.Count == 0)
            return;

        Dictionary<string, List<TypeParameterConstraintClauseSyntax>>? clausesByName = null;
        if (constraintClauses.Count > 0)
        {
            clausesByName = new(StringComparer.Ordinal);

            foreach (var clause in constraintClauses)
            {
                var name = clause.TypeParameter.Identifier.ValueText;

                if (!clausesByName.TryGetValue(name, out var list))
                    clausesByName[name] = list = new List<TypeParameterConstraintClauseSyntax>();

                list.Add(clause);
            }
        }

        var builder = ImmutableArray.CreateBuilder<ITypeParameterSymbol>(typeParameterList.Parameters.Count);
        var ordinal = 0;

        foreach (var parameter in typeParameterList.Parameters)
        {
            var identifier = parameter.Identifier;
            var location = syntaxTree.GetLocation(identifier.Span);
            var reference = parameter.GetReference();
            var (inlineKind, inlineRefs) = TypeParameterConstraintAnalyzer.AnalyzeInline(parameter);
            var clauseKind = TypeParameterConstraintKind.None;
            var clauseRefsBuilder = ImmutableArray.CreateBuilder<SyntaxReference>();

            if (clausesByName is not null &&
                clausesByName.TryGetValue(identifier.ValueText, out var matchingClauses))
            {
                foreach (var clause in matchingClauses)
                {
                    var (kind, references) = TypeParameterConstraintAnalyzer.AnalyzeClause(clause);
                    clauseKind |= kind;
                    clauseRefsBuilder.AddRange(references);
                }
            }

            builder.Add(new SourceTypeParameterSymbol(
                identifier.ValueText,
                macroSymbol.DefinitionType,
                macroSymbol.DefinitionType,
                macroSymbol.ContainingNamespace,
                [location],
                [reference],
                ordinal++,
                inlineKind | clauseKind,
                inlineRefs.AddRange(clauseRefsBuilder.ToImmutable()),
                GetDeclaredVariance(parameter)));
        }

        macroSymbol.SetTypeParameters(builder.ToImmutable());
    }

    internal static void ReportUnknownConstraintClauseTypeParameters(
        TypeParameterListSyntax? typeParameterList,
        SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses,
        DiagnosticBag? diagnostics)
    {
        if (diagnostics is null || constraintClauses.Count == 0)
            return;

        var declared = typeParameterList is null
            ? new HashSet<string>(StringComparer.Ordinal)
            : new HashSet<string>(
                typeParameterList.Parameters.Select(static parameter => parameter.Identifier.ValueText),
                StringComparer.Ordinal);

        foreach (var clause in constraintClauses)
        {
            var name = clause.TypeParameter.Identifier.ValueText;
            if (!declared.Contains(name))
                diagnostics.ReportUnknownTypeParameterInConstraintClause(name, clause.TypeParameter.GetLocation());
        }
    }

    private static VarianceKind GetDeclaredVariance(TypeParameterSyntax parameter)
        => parameter.VarianceKeyword.Kind switch
        {
            SyntaxKind.OutKeyword => VarianceKind.Out,
            SyntaxKind.InKeyword => VarianceKind.In,
            _ => VarianceKind.None,
        };
}
