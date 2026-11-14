using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class AliasSymbolContractTests
{
    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    [InlineData(5)]
    public void FactoryPreservesTargetKindAndSemanticIdentity(int kind)
    {
        Symbol target = kind switch
        {
            0 => Make<NamespaceSymbol>(SymbolKind.Namespace, "Original"),
            1 => Make<NamedTypeSymbol>(SymbolKind.Type, "Original"),
            2 => Make<TypeSymbol>(SymbolKind.Type, "Original"),
            3 => Make<MethodSymbol>(SymbolKind.Method, "Original"),
            4 => Make<PropertySymbol>(SymbolKind.Property, "Original"),
            _ => Make<FieldSymbol>(SymbolKind.Field, "Original")
        };
        Set(target, "Equals", new Func<object?[]?, object?>(args => ReferenceEquals(args![0], target)));
        var alias = AliasSymbolFactory.Create("Local", target);
        var second = AliasSymbolFactory.Create("Other", target);
        Assert.Equal("Local", alias.Name);
        Assert.Equal("Original", alias.MetadataName);
        Assert.Equal(target.Kind, alias.Kind);
        Assert.True(alias.IsAlias);
        Assert.Same(target, alias.UnderlyingSymbol);
        Assert.True(alias.Equals(target));
        Assert.True(alias.Equals(second));
        Assert.True(alias.Equals(second, SymbolEqualityComparer.Default));
        Assert.False(alias.Equals(null));
        Assert.True(SymbolEqualityComparer.Default.Equals(alias, target));
        Assert.Equal(target is NamedTypeSymbol, alias is NamedTypeSymbol);
        Assert.Equal(target is NamespaceSymbol, alias is NamespaceSymbol);
        Assert.Equal(target is MethodSymbol, alias is MethodSymbol);
        Assert.Equal(target is PropertySymbol, alias is PropertySymbol);
        Assert.Equal(target is FieldSymbol, alias is FieldSymbol);
    }

    [Fact]
    public void NamespaceAliasRetainsLogicalModuleIdentity()
    {
        var target = Make<NamespaceSymbol>(SymbolKind.Namespace, "Module");
        Set(target, "get_IsModule", true);
        var alias = Assert.IsAssignableFrom<NamespaceSymbol>(AliasSymbolFactory.Create("Local", target));
        Assert.True(alias.IsModule);
    }

    [Fact]
    public void FieldAliasRetainsReferenceKindAndAssociatedMember()
    {
        var target = Make<FieldSymbol>(SymbolKind.Field, "Field");
        var property = Make<PropertySymbol>(SymbolKind.Property, "Property");
        Set(target, "get_RefKind", RefKind.Ref);
        Set(target, "get_AssociatedSymbol", property);
        var alias = Assert.IsAssignableFrom<FieldSymbol>(AliasSymbolFactory.Create("Local", target));
        Assert.Equal(RefKind.Ref, alias.RefKind);
        Assert.Same(property, alias.AssociatedSymbol);
    }

    [Fact]
    public void MethodAliasRetainsAssociatedMember()
    {
        var target = Make<MethodSymbol>(SymbolKind.Method, "Getter");
        var property = Make<PropertySymbol>(SymbolKind.Property, "Property");
        Set(target, "get_AssociatedSymbol", property);
        var alias = Assert.IsAssignableFrom<MethodSymbol>(AliasSymbolFactory.Create("Local", target));
        Assert.Same(property, alias.AssociatedSymbol);
    }

    [Fact]
    public void PropertyAliasRetainsDefinitionAndDeclaredIndexParameters()
    {
        var target = Make<PropertySymbol>(SymbolKind.Property, "Property");
        var definition = Make<PropertySymbol>(SymbolKind.Property, "Definition");
        var implemented = Make<PropertySymbol>(SymbolKind.Property, "InterfaceProperty");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "Index");
        Set(target, "get_OriginalDefinition", definition);
        Set(target, "get_Parameters", ImmutableArray.Create(parameter));
        Set(target, "get_ExplicitInterfaceImplementations", ImmutableArray.Create(implemented));
        Set(target, "get_IsExtensionProperty", true);
        Set(target, "get_IsMutable", true);
        Set(target, "get_IsIndexer", true);
        Set(target, "get_GetMethod", null);
        Set(target, "get_SetMethod", null);
        var alias = Assert.IsAssignableFrom<PropertySymbol>(AliasSymbolFactory.Create("Local", target));
        Assert.Same(definition, alias.OriginalDefinition);
        Assert.Same(parameter, Assert.Single(alias.Parameters));
        Assert.Same(implemented, Assert.Single(alias.ExplicitInterfaceImplementations));
        Assert.True(alias.IsExtensionProperty);
        Assert.True(alias.IsMutable);
    }

    [Fact]
    public void FactoryRejectsUnsupportedTargets()
    {
        var target = Make<EventSymbol>(SymbolKind.Event, "Event");
        Assert.Equal("underlying", Assert.Throws<ArgumentException>(() => AliasSymbolFactory.Create("Local", target)).ParamName);
    }
}
