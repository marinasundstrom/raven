using System;
using System.Collections.Immutable;
using System.Linq;
using System.Text;

namespace Raven.CodeAnalysis.Symbols;

internal static class ClosureFrameSymbolFactory
{
    internal static SourceNamedTypeSymbol Create(MethodSymbol owner)
    {
        if (owner is null)
            throw new ArgumentNullException(nameof(owner));

        var assembly = owner.ContainingAssembly;
        var baseType = (assembly is SourceDeclarationServiceProvider provider
            ? provider.DeclarationServices.GetSpecialType(SpecialType.System_Object)
            : assembly?.GetTypeByMetadataName("System.Object"))
            ?? throw new InvalidOperationException("Unable to resolve System.Object for closure frame.");

        var name = CreateClosureName(owner);
        var closureSymbol = new SourceNamedTypeSymbol(
            name,
            baseType,
            TypeKind.Class,
            owner.ContainingSymbol ?? throw new InvalidOperationException("Closure frame owner must have a containing symbol."),
            containingType: owner.ContainingType,
            containingNamespace: owner.ContainingNamespace,
            locations: owner.Locations.ToArray(),
            declaringSyntaxReferences: owner.DeclaringSyntaxReferences.ToArray(),
            isSealed: true,
            declaredAccessibility: Accessibility.Private,
            metadataName: name);

        if (!owner.TypeParameters.IsDefaultOrEmpty)
            closureSymbol.SetTypeParameters(CloneClosureTypeParameters(owner.TypeParameters, closureSymbol));

        return closureSymbol;
    }

    private static string CreateClosureName(MethodSymbol owner)
    {
        var sourceName = owner.MetadataName;
        if (string.IsNullOrWhiteSpace(sourceName))
            sourceName = string.IsNullOrWhiteSpace(owner.Name) ? owner.MethodKind.ToString() : owner.Name;

        var builder = new StringBuilder("<>c__DisplayClass_");
        foreach (var ch in sourceName)
            builder.Append(char.IsLetterOrDigit(ch) ? ch : '_');

        return builder.ToString();
    }

    internal static ImmutableArray<TypeParameterSymbol> CloneClosureTypeParameters(
        ImmutableArray<TypeParameterSymbol> parameters,
        SourceNamedTypeSymbol closureSymbol)
    {
        var builder = ImmutableArray.CreateBuilder<TypeParameterSymbol>(parameters.Length);
        foreach (var typeParameter in parameters)
        {
            var clone = new SourceTypeParameterSymbol(
                typeParameter.Name,
                closureSymbol,
                closureSymbol,
                closureSymbol.ContainingNamespace,
                typeParameter.Locations.ToArray(),
                typeParameter.DeclaringSyntaxReferences.ToArray(),
                builder.Count,
                typeParameter.ConstraintKind,
                typeParameter is SourceTypeParameterSymbol sourceTypeParameter
                    ? sourceTypeParameter.ConstraintTypeReferences
                    : ImmutableArray<SyntaxReference>.Empty,
                typeParameter.Variance);

            var constraintTypes = typeParameter.ConstraintTypes;
            if (!constraintTypes.IsDefaultOrEmpty)
                clone.SetConstraintTypes(constraintTypes);

            builder.Add(clone);
        }

        return builder.MoveToImmutable();
    }
}
