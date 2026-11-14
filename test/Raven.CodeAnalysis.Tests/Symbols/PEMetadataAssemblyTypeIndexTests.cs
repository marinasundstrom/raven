using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEMetadataAssemblyTypeIndexTests
{
    [Fact]
    public void AssemblyStateRetainsCacheIdentityAndDelegatesTypeQueries()
    {
        var type = typeof(PETypeIndexOwner<>);
        var state = PEMetadataAssemblyState.Create(type.Assembly);

        Assert.Same(state, PEMetadataAssemblyState.Create(type.Assembly));
        Assert.Contains(type, state.GetTopLevelTypes(type.Namespace!));
        Assert.Equal<Type>([type], state.GetTopLevelTypes(type.Namespace!, "PETypeIndexOwner"));
        Assert.Equal<Type>([type], state.GetTopLevelTypes(type.Namespace!, "PETypeIndexOwner`1"));
        Assert.Contains(type, state.GetTypesBySimpleName("PETypeIndexOwner", 1));
        Assert.True(state.NamespaceExists("Raven.CodeAnalysis.Tests"));
        Assert.Contains("Symbols", state.GetDirectNestedNamespaceNames("Raven.CodeAnalysis.Tests"));
    }
}
