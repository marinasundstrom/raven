using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private SourceMethodSymbol? FindReusableMethodSignatureSkeleton(string metadataName, MethodDeclarationSyntax declaration)
    {
        foreach (var member in _containingType.GetMembers(metadataName))
            if (member is SourceMethodSymbol { IsSignatureSkeleton: true } method && OwnsMethodDeclaration(method, declaration))
                return method;

        return null;
    }

    private void RemoveSupersededMethodSignatures(string metadataName, MethodDeclarationSyntax declaration,
        SourceMethodSymbol completedMethod, (TypeSymbol type, RefKind refKind)[] signature)
    {
        if (_containingType is not SourceNamedTypeSymbol sourceType)
            return;

        // A primary constructor in another part may already have supplied the positional method.
        var replacesPositional = metadataName == "Deconstruct" && sourceType.HasPartialModifier &&
            !sourceType.DeconstructProperties.IsDefaultOrEmpty && !completedMethod.IsStatic &&
            !completedMethod.IsGenericMethod && completedMethod.ReturnType.SpecialType == SpecialType.System_Unit;

        // GetMembers returns an immutable snapshot. Other parts may still need their own preliminary symbols.
        foreach (var member in sourceType.GetMembers(metadataName))
        {
            if (member is SourceMethodSymbol { IsSignatureSkeleton: true, IsPartialMember: false } method &&
                !ReferenceEquals(method, completedMethod) && OwnsMethodDeclaration(method, declaration))
                sourceType.RemoveMember(method);
            else if (replacesPositional && member is SourceMethodSymbol generated &&
                     generated.DeclaringSyntaxReferences.IsDefaultOrEmpty && SignaturesMatch(generated, signature))
                sourceType.RemoveMember(generated);
        }
    }

    private bool OwnsMethodDeclaration(SourceMethodSymbol method, MethodDeclarationSyntax declaration)
        => SymbolDeclarationUtilities.HasDeclaringSpan(method, declaration) || IsSameEffectiveDeclaration(method, declaration);
}
