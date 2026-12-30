using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class TypeParameterConstraintAnalyzer
{
    public static (TypeParameterConstraintKind kind, ImmutableArray<SyntaxReference> typeRefs)
        AnalyzeInline(TypeParameterSyntax parameter) => AnalyzeConstraintList(parameter.Constraints);

    public static (TypeParameterConstraintKind kind, ImmutableArray<SyntaxReference> typeRefs)
        AnalyzeClause(TypeParameterConstraintClauseSyntax clause) => AnalyzeConstraintList(clause.Constraints);

    private static (TypeParameterConstraintKind kind, ImmutableArray<SyntaxReference> typeRefs)
        AnalyzeConstraintList(SeparatedSyntaxList<TypeParameterConstraintSyntax> constraints)
    {
        var kind = TypeParameterConstraintKind.None;
        ImmutableArray<SyntaxReference>.Builder? typeRefs = null;

        foreach (var constraint in constraints)
        {
            switch (constraint)
            {
                case FunctionConstraintSyntax:
                    kind |= TypeParameterConstraintKind.FunctionType;
                    break;

                case ClassConstraintSyntax:
                    kind |= TypeParameterConstraintKind.ReferenceType;
                    break;

                case StructConstraintSyntax:
                    kind |= TypeParameterConstraintKind.ValueType;
                    break;

                case TypeConstraintSyntax { Type: IdentifierNameSyntax { Identifier.Text: "notnull" } }:
                    kind |= TypeParameterConstraintKind.NotNull;
                    break;

                case TypeConstraintSyntax bound:
                    kind |= TypeParameterConstraintKind.TypeConstraint;
                    typeRefs ??= ImmutableArray.CreateBuilder<SyntaxReference>(constraints.Count);
                    AddTypeReferences(bound.Type, typeRefs);
                    break;

                case ConstructorConstraintSyntax:
                    kind |= TypeParameterConstraintKind.Constructor;
                    break;

                case AllowsRefStructConstraintSyntax:
                    kind |= TypeParameterConstraintKind.AllowByRefLike;
                    break;
            }
        }

        return (kind, typeRefs?.DrainToImmutable() ?? ImmutableArray<SyntaxReference>.Empty);
    }

    private static void AddTypeReferences(TypeSyntax type, ImmutableArray<SyntaxReference>.Builder references)
    {
        switch (type)
        {
            case ParenthesizedTypeSyntax parenthesized:
                AddTypeReferences(parenthesized.Type, references);
                break;
            case IntersectionTypeSyntax intersection:
                foreach (var constituent in intersection.Types)
                    AddTypeReferences(constituent, references);
                break;
            default:
                references.Add(type.GetReference());
                break;
        }
    }

    internal static void ValidateStructuralConstraints(SourceTypeParameterSymbol parameter, DiagnosticBag diagnostics)
    {
        var kind = parameter.ConstraintKind;
        if (kind.HasFlag(TypeParameterConstraintKind.FunctionType) &&
            (parameter.ContainingSymbol?.ContainingAssembly is not SourceAssemblySymbol assembly ||
                !assembly.Compilation.UsesStructuralFunctions || kind != TypeParameterConstraintKind.FunctionType))
            diagnostics.ReportInvalidFunctionConstraint(parameter.Locations.FirstOrDefault() ?? Location.None);

        var references = parameter.ConstraintTypeReferences;
        if (!references.Any(static reference => reference.GetSyntax().Parent?.FirstAncestorOrSelf<IntersectionTypeSyntax>() is not null))
            return;

        var types = parameter.ConstraintTypes;
        TypeSymbol? classBound = null;
        for (var i = 0; i < types.Length; i++)
        {
            var type = types[i];
            var syntax = references[i].GetSyntax();
            if (syntax is UnionTypeSyntax)
            {
                diagnostics.ReportInvalidIntersectionConstraint(syntax.GetLocation());
                continue;
            }

            if (type.TypeKind is TypeKind.Error or TypeKind.Interface)
                continue;

            if (type is NamedTypeSymbol { TypeKind: TypeKind.Class, IsClosed: false } &&
                !kind.HasFlag(TypeParameterConstraintKind.ValueType) &&
                (classBound is null || SymbolEqualityComparer.Default.Equals(classBound, type)))
            {
                classBound = type;
                continue;
            }

            diagnostics.ReportInvalidIntersectionConstraint(syntax.GetLocation());
        }
    }
}
