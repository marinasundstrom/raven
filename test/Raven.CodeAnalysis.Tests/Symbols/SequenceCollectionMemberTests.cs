using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class SequenceCollectionMemberTests
{
    [Theory]
    [InlineData(TypeKind.Interface, true)]
    [InlineData(TypeKind.Class, false)]
    [InlineData(TypeKind.Struct, false)]
    public void InheritedInterfacePropertiesFollowDirectMembersOnlyForInterfaceShapes(TypeKind kind, bool inherits)
    {
        var direct = MetadataSymbolFixture.Make<PropertySymbol>(SymbolKind.Property, "Count");
        var inherited = MetadataSymbolFixture.Make<PropertySymbol>(SymbolKind.Property, "Count");
        var owner = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, "Values", kind);
        var parent = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, "Parent", TypeKind.Interface);
        MetadataSymbolFixture.Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(direct));
        MetadataSymbolFixture.Set(parent, "GetMembers", ImmutableArray.Create<Symbol>(inherited));
        MetadataSymbolFixture.Set(owner, "get_AllInterfaces", ImmutableArray.Create(parent));
        var result = SequenceCollectionMembers.GetProperties(owner, "Count").ToArray();
        Assert.Equal(inherits ? 2 : 1, result.Length);
        Assert.Same(direct, result[0]);
        if (inherits) Assert.Same(inherited, result[1]);
    }
}
