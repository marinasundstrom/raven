using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface QualifiedNameBindingServices : GenericNameBindingServices
{
    NamespaceSymbol? LookupNamespace(NameSyntax name);
    ImmutableArray<Symbol> GetNamespaceMembers(NamespaceSymbol scope, string name);
    NamedTypeSymbol? LookupMetadataDefinition(string metadataName);
    NamedTypeLookupResult LookupQualifiedType(string[] parts, int? arity);
}

internal abstract partial class Binder
{
    internal static ResolveTypeResult BindQualifiedName<T>(QualifiedNameSyntax syntax, T context) where T : QualifiedNameBindingServices
    {
        if (syntax.Right is not SimpleNameSyntax right)
            return Fail(context.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.QualifiedTypeNotFound);

        var name = right.Identifier.ValueText;
        var generic = right as GenericNameSyntax;
        var arity = generic is null ? 0 : TypeNameSyntaxFacts.Arity(generic);
        var left = syntax.Left;

        // Probing a type first can re-enter binding of an incomplete base list.
        if (context.LookupNamespace(left) is { } scope &&
            SelectNamespaceDefinition(context, scope, name, arity) is { } member)
            return BindQualifiedMember(member, generic, context);

        var owner = context.Resolve(left);
        if (owner.Success && owner.ResolvedType is NamedTypeSymbol type)
        {
            var nested = BindNestedMember(syntax, context, type, name, arity, generic);
            if (nested is not null)
                return nested;
        }
        else if (owner.Failed && owner.FailureKinds.Contains(TypeResolutionFailureKind.ArityMismatch) &&
                 !CanUseLogicalSealedHierarchyQualifier(context, left, name))
        {
            return owner;
        }

        var lookup = context.LookupQualifiedType(TypeNameSyntaxFacts.Flatten(syntax), generic is null ? null : arity);
        if (lookup.IsAmbiguous)
            return Ambiguous(context.ErrorTypeSymbol, syntax, lookup.Candidates);
        if (lookup.Definition is not { } definition)
            return Fail(context.ErrorTypeSymbol, syntax, generic is null
                ? TypeResolutionFailureKind.QualifiedTypeNotFound : TypeResolutionFailureKind.QualifiedGenericTypeNotFound);
        if (generic is null && RequiresExplicitTypeArguments(definition))
            return Fail(context.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.ArityMismatch, definition);

        return BindQualifiedMember(definition, generic, context);
    }

    private static ResolveTypeResult BindQualifiedMember<T>(NamedTypeSymbol definition, GenericNameSyntax? generic, T context)
        where T : QualifiedNameBindingServices
        => generic is null ? NamedResult(definition) : BindGenericDefinition(definition, generic.TypeArgumentList, context);

    private static NamedTypeSymbol? SelectNamespaceDefinition<T>(T context, NamespaceSymbol scope, string name, int arity)
        where T : QualifiedNameBindingServices
    {
        foreach (var member in context.GetNamespaceMembers(scope, name))
        {
            if (member is not NamedTypeSymbol candidate)
                continue;
            var definition = NormalizeDefinition(candidate);
            if (definition.Arity != arity)
                continue;
            if (candidate is ConstructedNamedTypeSymbol)
                definition = candidate;
            if (definition.OriginalDefinition is SourceNamedTypeSymbol)
                return definition;

            // Namespace enumeration alone does not establish metadata identity.
            return context.LookupMetadataDefinition(definition.ToFullyQualifiedMetadataName()) ?? definition;
        }

        return null;
    }

    private static ResolveTypeResult? BindNestedMember<T>(QualifiedNameSyntax syntax, T context, NamedTypeSymbol owner,
        string name, int arity, GenericNameSyntax? generic) where T : QualifiedNameBindingServices
    {
        NamedTypeSymbol? match = null;
        NamedTypeSymbol? mismatch = null;
        var mismatchCount = 0;
        ImmutableArray<NamedTypeSymbol>.Builder? ambiguous = null;
        foreach (var member in owner.GetMembers(name))
        {
            if (member is not NamedTypeSymbol candidate)
                continue;
            if (candidate.Arity != arity)
            {
                mismatch = candidate;
                mismatchCount++;
                continue;
            }

            if (match is null)
                match = candidate;
            else
            {
                if (ambiguous is null)
                {
                    ambiguous = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
                    ambiguous.Add(match);
                }
                ambiguous.Add(candidate);
            }
        }

        if (ambiguous is not null)
            return Ambiguous(context.ErrorTypeSymbol, syntax, ambiguous.DrainToImmutable());
        if (match is not null)
            return BindQualifiedMember(match, generic, context);
        if (mismatchCount == 0)
            return null;

        return Fail(context.ErrorTypeSymbol, syntax, TypeResolutionFailureKind.ArityMismatch, mismatchCount == 1 ? mismatch : null);
    }

    private static bool CanUseLogicalSealedHierarchyQualifier<T>(T context, NameSyntax left, string name)
        where T : QualifiedNameBindingServices
    {
        var lookup = context.LookupQualifiedType(TypeNameSyntaxFacts.Flatten(left), null);
        if (lookup.Definition is not { IsSealedHierarchy: true } root)
            return false;

        foreach (var member in root.GetMembers(name))
        {
            if (member is NamedTypeSymbol type && TypeParameterScope.IsDirectCase(root, type))
                return true;
        }

        return false;
    }
}
