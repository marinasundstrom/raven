using System.Collections.Immutable;
using System.Runtime.CompilerServices;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

public sealed class CollectionBuilderDiscoveryTests
{
    [Fact, Trait("Target", "Shared")]
    public void DefinitionAttributeWinsWithoutHostLookup()
    {
        var definition = Named("A", "Example.Items");
        var target = Named("A", "Example.Items");
        Set(target, "get_OriginalDefinition", definition);
        var builder = Named("A", "Example.Builder");
        var attribute = Named("System", "System.Runtime.CompilerServices.CollectionBuilderAttribute");
        var constructor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        var method = new TypedConstant(null, "Build", TypedConstantKind.Primitive);
        Set(definition, "GetAttributes", ImmutableArray.Create(
            new AttributeData(attribute, constructor, [], [], null),
            new AttributeData(attribute, constructor, [new TypedConstant(null, builder, TypedConstantKind.Type), method], [], null)));

        var factory = CollectionBuilderDiscovery.Find(new Lookup(), target);

        Assert.Same(builder, factory?.Builder);
        Assert.Equal("Build", factory?.Method);
    }

    [Fact, Trait("Target", "Shared")]
    public void CyclicNonMetadataTypesDoNotProbeTheHost()
    {
        var target = Named("A", "Example.Items");
        var other = Named("A", "Example.Other");
        Set(target, "GetAttributes", ImmutableArray<AttributeData>.Empty);
        Set(target, "get_ConstructedFrom", other);
        Set(other, "get_ConstructedFrom", target);

        Assert.Null(CollectionBuilderDiscovery.Find(new Lookup(), target));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true, "Example.Items`1", true)]
    [InlineData(false, "Example.Items`1", false)]
    [InlineData(true, "Other.Items`1", false)]
    public void ConventionChecksStaticFactoryAndReturnIdentity(bool isStatic, string resultName, bool expected)
    {
        var target = Named("A", "Example.Items");
        Set(target.ContainingNamespace!, "get_IsGlobalNamespace", false);
        Set(target, "get_Arity", 1);
        Set(target, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(Parameter("T", 0)));
        var builder = Named("A", "Example.Items");
        var method = Make<MethodSymbol>(SymbolKind.Method, "Create");
        var result = Named("A", resultName);
        Set(result, "get_OriginalDefinition", null);
        Set(method, "get_IsStatic", isStatic);
        Set(method, "get_ReturnType", result);
        Set(builder, "GetMembers", ImmutableArray.Create<Symbol>(method));

        var factory = CollectionBuilderDiscovery.ByConvention(new Lookup("Example.Items", builder), target, "Example.Items`1");

        Assert.Equal(expected, factory.HasValue);
        if (expected)
        {
            Assert.Same(builder, factory?.Builder);
            Assert.Equal("Create", factory?.Method);
        }
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetReflectionResolvesNestedBuilderByMetadataName()
    {
        var builder = Named("A", "Example.Builder");
        var lookup = new Lookup(typeof(NestedBuilder).FullName, builder);
        var factory = PeCollectionBuilderDiscovery.Decode(lookup, typeof(Items).GetCustomAttributesData());

        Assert.Same(builder, factory?.Builder);
        Assert.Equal("Build", factory?.Method);
    }

    [CollectionBuilder(typeof(NestedBuilder), "Build")]
    private sealed class Items : List<int>;

    private static class NestedBuilder
    {
        public static Items Build(ReadOnlySpan<int> values) => new();
    }

    private sealed class Lookup(string? expected = null, NamedTypeSymbol? builder = null) : CollectionBuilderLookup
    {
        public NamedTypeSymbol? LookupBuilder(string metadataName)
        {
            Assert.Equal(expected, metadataName);
            return builder;
        }
    }
}
