using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class OverrideLookupTests
{
    [Fact]
    public void OverrideHidesOnlyTheMatchingInheritedSlot()
    {
        var lookup = new OverrideLookup();
        var input = Named("Library", "Expr");
        var parent = Named("Library", "Parent");
        var child = Named("Library", "Child");
        Set(input, "get_IsValueType", false);
        Assert.True(lookup.TryInclude(Visit(child, Annotated(input), isOverride: true)));
        Assert.True(lookup.TryInclude(Visit(child, input)));
        Assert.True(lookup.TryInclude(Visit(parent, input, kind: RefKind.Ref)));
        Assert.True(lookup.TryInclude(Visit(parent, Named("Library", "Other"))));
        Assert.False(lookup.TryInclude(Visit(parent, input)));
    }

    [Fact]
    public void OrdinaryMethodDoesNotHideAnInheritedVirtualSlot()
    {
        var lookup = new OverrideLookup();
        var input = Named("Library", "Expr");
        Assert.True(lookup.TryInclude(Visit(Named("Library", "Child"), input)));
        Assert.True(lookup.TryInclude(Visit(Named("Library", "Parent"), input)));
    }

    private static MethodSymbol Visit(NamedTypeSymbol owner, TypeSymbol type, bool isOverride = false, RefKind kind = RefKind.None)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", kind);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Visit");
        Set(method, "get_ContainingType", owner);
        Set(method, "get_IsOverride", isOverride);
        Set(method, "get_IsVirtual", true);
        Set(method, "get_IsStatic", false);
        Set(method, "get_Arity", 0);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        return method;
    }
}
