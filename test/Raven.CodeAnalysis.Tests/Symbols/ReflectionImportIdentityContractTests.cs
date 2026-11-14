using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class ReflectionImportIdentityContractTests
{
    [Theory]
    [InlineData(typeof(int?), true)]
    [InlineData(typeof(Nullable<>), false)]
    [InlineData(typeof(string), false)]
    [InlineData(typeof(List<int>), false)]
    public void NullableRecognitionRequiresAConstructedCoreValueType(Type type, bool expected)
        => Assert.Equal(expected, ReflectionTypeExtensions.IsNullableValueType(type));

    [Fact]
    public void NestedGenericArgumentsAreSlicedByDeclaredArity()
    {
        var type = typeof(Outer<int>.Inner<string>);
        var chain = ReflectionTypeExtensions.DeclaringTypeChain(type);
        Assert.Equal(new[] { typeof(ReflectionImportIdentityContractTests), typeof(Outer<>), type }, chain);
        Assert.True(ReflectionTypeExtensions.RequiresNestedChainResolution(type));
        Assert.Equal(2, ReflectionTypeExtensions.TotalRuntimeArity(type));
        Assert.Equal(("Inner", 1), ReflectionTypeExtensions.NestedNameAndDeclaredArity(type));
        var slices = ReflectionGenericArgumentExtensions.SliceGenericArgumentsPerLevel(type, chain);
        Assert.Empty(slices[0]);
        Assert.Equal(new[] { typeof(int) }, slices[1]);
        Assert.Equal(new[] { typeof(string) }, slices[2]);
    }

    [Fact]
    public void NestedNonGenericLevelInheritsArgumentsWithoutDeclaringThem()
    {
        var type = typeof(Outer<int>.Leaf);
        Assert.Equal(0, ReflectionTypeExtensions.DeclaredArity(type));
        var slices = ReflectionGenericArgumentExtensions.SliceGenericArgumentsPerLevel(type, ReflectionTypeExtensions.DeclaringTypeChain(type));
        Assert.Equal(new[] { typeof(int) }, slices[1]);
        Assert.Empty(slices[2]);
    }

    [Theory]
    [InlineData(typeof(List<>))]
    [InlineData(typeof(Outer<>.Inner<>))]
    public void OpenTypesAreNotCachedByMetadataName(Type type)
    {
        Assert.False(ReflectionMetadataCacheKey.TryCreate(type, out var key));
        Assert.Null(key);
        Assert.False(ReflectionMetadataCacheKey.TryCreate(type.GetGenericArguments()[0], out key));
        Assert.Null(key);
    }

    [Fact]
    public void ClosedNestedKeysRetainTheirArguments()
    {
        Assert.True(ReflectionMetadataCacheKey.TryCreate(typeof(Outer<int>.Inner<string>), out var first));
        Assert.True(ReflectionMetadataCacheKey.TryCreate(typeof(Outer<int>.Inner<bool>), out var second));
        Assert.NotEqual(first, second);
        Assert.True(ReflectionMetadataCacheKey.TryCreate(typeof(Outer<int>.Inner<string>), out var repeated));
        Assert.Equal(first, repeated);
    }

    [Theory]
    [InlineData(typeof(int[]), typeof(int[,]))]
    [InlineData(typeof(List<int>), typeof(List<string>))]
    public void ClosedShapesHaveDistinctKeys(Type first, Type second)
    {
        Assert.True(ReflectionMetadataCacheKey.TryCreate(first, out var firstKey));
        Assert.True(ReflectionMetadataCacheKey.TryCreate(second, out var secondKey));
        Assert.NotEqual(firstKey, secondKey);
    }

    [Fact]
    public void ConstructedMethodsUseDefinitionIdentity()
    {
        var definition = typeof(Enumerable).GetMethod(nameof(Enumerable.Empty))!;
        var expected = MethodIdentity.Create(definition);
        var actual = MethodIdentity.Create(definition.MakeGenericMethod(typeof(int)));
        Assert.Equal(expected, actual);
        Assert.True(expected == actual);
        Assert.False(expected != actual);
        Assert.Equal(expected.GetHashCode(), actual.GetHashCode());
        Assert.Equal(1, actual.GenericArity);
        Assert.Equal(definition.MetadataToken, actual.MetadataToken);
    }

    [Fact]
    public void MethodIdentityKeepsRecordValueAndDisplaySemantics()
    {
        var identity = new MethodIdentity(null, Guid.Empty, 0, null, "M", 0);
        Assert.Equal(identity, new MethodIdentity(null, Guid.Empty, 0, null, "M", 0));
        Assert.NotEqual(identity, identity with { Name = "Other" });
        Assert.Equal("MethodIdentity { ModuleName = , ModuleVersionId = 00000000-0000-0000-0000-000000000000, MetadataToken = 0, DeclaringTypeName = , Name = M, GenericArity = 0 }", identity.ToString());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NestedLookupPrefersExactArityAndReadsEachNameOnce(bool includeExact)
    {
        var owner = MetadataSymbolFixture.Named("Owner", "Fixture.Owner");
        var fallback = MetadataSymbolFixture.Named("Inner", "Fixture.Inner");
        var exact = MetadataSymbolFixture.Named("Inner", "Fixture.Inner`1");
        var reads = 0;
        MetadataSymbolFixture.Set(fallback, "get_Name", new Func<object?[]?, object?>(_ => { reads++; return "Inner"; }));
        MetadataSymbolFixture.Set(fallback, "get_Arity", 0);
        MetadataSymbolFixture.Set(exact, "get_Arity", 1);
        MetadataSymbolFixture.Set(exact, "get_Name", "Inner");
        MetadataSymbolFixture.Set(owner, "GetMembers", includeExact ? ImmutableArray.Create<Symbol>(fallback, exact) : ImmutableArray.Create<Symbol>(fallback));
        Assert.Same(includeExact ? exact : fallback, SymbolNestedLookupExtensions.FindNestedTypeForRuntime(owner, typeof(Outer<int>.Inner<string>)));
        Assert.Equal(1, reads);
    }

    public class Outer<T>
    {
        public class Inner<U> { }
        public class Leaf { }
    }
}
