using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class AccessibilityUtilitiesContractTests
{
    [Fact]
    public void RepeatedAndRecursiveBoundsVisitEachSymbolOnceInDeclarationOrder()
    {
        var root = Named("Library", "Box");
        var first = Named("Library", "Hidden");
        var second = Named("Library", "Hidden");
        Set(root, "get_DeclaredAccessibility", Accessibility.Public);
        Set(first, "get_DeclaredAccessibility", Accessibility.Internal);
        Set(second, "get_DeclaredAccessibility", Accessibility.Private);
        Set(root, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(first, first, second));
        Set(first, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(root));
        ((IdentityProxy)first).ReadOnce.Add("get_TypeArguments");

        var inaccessible = AccessibilityUtilities.GetLessAccessibleConstituentTypes(root, Accessibility.Public);

        Assert.Collection(inaccessible, type => Assert.Same(first, type), type => Assert.Same(second, type));
    }

    [Theory]
    [InlineData(Accessibility.ProtectedAndProtected, Accessibility.Internal, Accessibility.ProtectedAndInternal)]
    [InlineData(Accessibility.ProtectedOrInternal, Accessibility.Internal, Accessibility.Internal)]
    [InlineData(Accessibility.ProtectedOrInternal, Accessibility.ProtectedAndProtected, Accessibility.ProtectedAndProtected)]
    [InlineData(Accessibility.Private, Accessibility.Public, Accessibility.Private)]
    [InlineData(Accessibility.NotApplicable, Accessibility.Internal, Accessibility.Internal)]
    public void NestedAccessibilityIntersectsMemberAndOwner(Accessibility member, Accessibility owner, Accessibility expected)
    {
        var container = Named("Library", "Container");
        Set(container, "get_DeclaredAccessibility", owner);
        Assert.Equal(expected, AccessibilityUtilities.GetEffectiveAccessibility(member, container));
    }
}
