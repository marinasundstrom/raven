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

    private void RemoveStaleMethodSignatureSkeletons(string metadataName, MethodDeclarationSyntax declaration,
        SourceMethodSymbol completedMethod)
    {
        if (_containingType is not SourceNamedTypeSymbol sourceType)
            return;

        // GetMembers returns an immutable snapshot. Other parts may still need their own preliminary symbols.
        foreach (var member in sourceType.GetMembers(metadataName))
        {
            if (member is SourceMethodSymbol { IsSignatureSkeleton: true, IsPartialMember: false } method &&
                !ReferenceEquals(method, completedMethod) && OwnsMethodDeclaration(method, declaration))
                sourceType.RemoveMember(method);
        }
    }

    private bool OwnsMethodDeclaration(SourceMethodSymbol method, MethodDeclarationSyntax declaration)
        => SymbolDeclarationUtilities.HasDeclaringSpan(method, declaration) || IsSameEffectiveDeclaration(method, declaration);
}
