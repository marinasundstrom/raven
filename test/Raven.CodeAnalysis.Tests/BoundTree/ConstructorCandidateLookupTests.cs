using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ConstructorCandidateLookupTests
{
    [Fact]
    public void FilterPreservesAccessibleOrderAndReusesTheOriginalGroupWithinTheOwner()
    {
        var before = Constructor(Accessibility.Public);
        var hidden = Constructor(Accessibility.Private);
        var after = Constructor(Accessibility.Internal);
        var group = ImmutableArray.Create(before, hidden, after);
        Assert.Equal<MethodSymbol>([before, after], ConstructorCandidateLookup.ForBinding(new Context(false), group));
        Assert.True(group == ConstructorCandidateLookup.ForBinding(new Context(true), group));
    }

    [Fact]
    public void CompletelyInaccessibleGroupsRemainAvailableForDiagnostics()
    {
        var group = ImmutableArray.Create(Constructor(Accessibility.Private), Constructor(Accessibility.Private));
        Assert.True(group == ConstructorCandidateLookup.ForBinding(new Context(false), group));
    }

    private static MethodSymbol Constructor(Accessibility accessibility)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(method, "get_DeclaredAccessibility", accessibility);
        return method;
    }

    private sealed class Context(bool withinOwner) : ConstructorAccessibility
    {
        public bool IsConstructorAccessible(MethodSymbol constructor)
            => withinOwner || constructor.DeclaredAccessibility != Accessibility.Private;
    }
}
