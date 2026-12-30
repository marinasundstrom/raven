using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PETypeIndexContractTests
{
    [Fact]
    public void EmptyIndexIncludesOnlyGlobalNamespace()
    {
        var index = PETypeIndex.Create([]);
        Assert.True(index.NamespaceExists(""));
        Assert.False(index.NamespaceExists("Missing"));
        Assert.Empty(index.GetTopLevelTypes(""));
        Assert.Empty(index.GetTopLevelTypes("Missing", "Type"));
        Assert.Empty(index.GetTypesBySimpleName("Type", 0));
        Assert.Empty(index.GetDirectNestedNamespaceNames(""));
    }

    [Fact]
    public void GenericLookupSupportsSimpleAndMetadataNames()
    {
        var index = PETypeIndex.Create([typeof(List<>), typeof(Dictionary<,>)]);
        Assert.Equal<Type>([typeof(List<>)], index.GetTopLevelTypes("System.Collections.Generic", "List"));
        Assert.Equal<Type>([typeof(List<>)], index.GetTopLevelTypes("System.Collections.Generic", "List`1"));
        Assert.Equal<Type>([typeof(Dictionary<,>)], index.GetTypesBySimpleName("Dictionary", 2));
        Assert.Empty(index.GetTypesBySimpleName("Dictionary", 1));
        Assert.Empty(index.GetTypesBySimpleName("Dictionary`2", 2));
    }

    [Fact]
    public void NestedTypesParticipateOnlyInSimpleNameIndex()
    {
        var nested = typeof(PETypeIndexOwner<>.Child<>);
        var index = PETypeIndex.Create([typeof(PETypeIndexOwner<>), nested]);
        Assert.Equal<Type>([typeof(PETypeIndexOwner<>)], index.GetTopLevelTypes(typeof(PETypeIndexOwner<>).Namespace!));
        Assert.Empty(index.GetTopLevelTypes(nested.Namespace!, "Child"));
        Assert.Equal<Type>([nested], index.GetTypesBySimpleName("Child", 1));
        Assert.Empty(index.GetTypesBySimpleName("Child", 2));
    }

    [Fact]
    public void NamespaceParentsAndDirectChildrenAreDistinctAndCaseSensitive()
    {
        var types = CreateTypes("Alpha.Beta.One", "Alpha.Beta.Two", "Alpha.Gamma.Three", "alpha.Lower", "Global");
        var index = PETypeIndex.Create(types);
        Assert.True(index.NamespaceExists("Alpha"));
        Assert.True(index.NamespaceExists("Alpha.Beta"));
        Assert.False(index.NamespaceExists("ALPHA"));
        Assert.Equal(new[] { "Alpha", "alpha" }, index.GetDirectNestedNamespaceNames("").Order(StringComparer.Ordinal));
        Assert.Equal(new[] { "Beta", "Gamma" }, index.GetDirectNestedNamespaceNames("Alpha").Order(StringComparer.Ordinal));
        Assert.Empty(index.GetDirectNestedNamespaceNames("Al"));
        Assert.Empty(index.GetDirectNestedNamespaceNames("Alpha.Beta"));
        Assert.Equal<Type>([types[4]], index.GetTopLevelTypes(""));
        Assert.Empty(index.GetTopLevelTypes("alpha", "lower"));
    }

    [Fact]
    public void SameNameDeclarationsRetainInputOrderAndIdentity()
    {
        var first = CreateTypes("Shared.Widget", "Other.Widget");
        var second = CreateTypes("Shared.Widget");
        var index = PETypeIndex.Create([first[0], second[0], first[1]]);
        Assert.Equal<Type>([first[0], second[0]], index.GetTopLevelTypes("Shared", "Widget"));
        Assert.Equal<Type>([first[0], second[0], first[1]], index.GetTypesBySimpleName("Widget", 0));
        Assert.NotSame(first[0], second[0]);
    }

    [Fact]
    public void SeparateIndexesDoNotShareDeclarations()
    {
        var first = PETypeIndex.Create([typeof(string)]);
        var second = PETypeIndex.Create([typeof(int)]);
        Assert.Empty(first.GetTypesBySimpleName("Int32", 0));
        Assert.Empty(second.GetTypesBySimpleName("String", 0));
        Parallel.For(0, 32, _ => Assert.Equal<Type>([typeof(string)], first.GetTopLevelTypes("System", "String")));
    }

    private static ImmutableArray<Type> CreateTypes(params string[] names)
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("TypeIndex" + Guid.NewGuid().ToString("N")), AssemblyBuilderAccess.Run);
        var module = assembly.DefineDynamicModule("test");
        return names.Select(name => (Type)module.DefineType(name, TypeAttributes.Public).CreateTypeInfo()!).ToImmutableArray();
    }

}

public class PETypeIndexOwner<T>
{
    public class Child<U> { }
}
