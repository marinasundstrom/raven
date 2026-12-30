using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private SourcePropertySymbol? TryGetExistingEffectivePropertySymbol(
        string name, bool isStatic, PropertyDeclarationSyntax declaration, TypeSymbol type,
        string metadataName, bool isDefinition, bool isImplementation)
    {
        SourcePropertySymbol? otherPart = null;
        foreach (var member in _containingType.GetMembers(name))
        {
            if (member is not SourcePropertySymbol property || property.IsIndexer || property.IsStatic != isStatic)
                continue;

            if (IsSameEffectiveDeclaration(property, declaration))
                return property;

            if (otherPart is null && property.IsPartialMember && property.MetadataName == metadataName &&
                ((isDefinition && !property.HasPartialDefinition) || (isImplementation && !property.HasPartialImplementation)) &&
                TypesMatchForExplicitImplementation(property.Type, type))
            {
                otherPart = property;
            }
        }

        // Join the parts before creating storage, accessors or body binders.
        otherPart?.AddDeclaration(declaration.GetLocation(), declaration.GetReference(), preferAsPrimary: isImplementation);
        return otherPart;
    }

    private SourceMethodSymbol? FindPropertyAccessor(
        PropertySymbol property, MethodKind kind, SyntaxNode syntax, bool isImplementation)
    {
        var accessor = kind == MethodKind.PropertyGet ? property.GetMethod : property.SetMethod;
        if (accessor is not SourceMethodSymbol { IsSignatureSkeleton: false } method || method.MethodKind != kind)
            return null;

        if (property is SourcePropertySymbol { IsPartialMember: true } && !IsSameEffectiveDeclaration(method, syntax))
            method.AddDeclaration(syntax.GetLocation(), syntax.GetReference(), preferAsPrimary: isImplementation);

        return method;
    }

    private static bool HasPropertyBody(PropertyDeclarationSyntax declaration)
    {
        if (declaration.ExpressionBody is not null)
            return true;

        if (declaration.AccessorList is { IsMissing: false } list)
        {
            foreach (var accessor in list.Accessors)
            {
                if (accessor.Body is not null || accessor.ExpressionBody is not null)
                    return true;
            }
        }

        return false;
    }
}
