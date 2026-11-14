using System.Collections.Immutable;
using System.Reflection;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEClosedHierarchyContractTests
{
    [Fact]
    public void LegacyAttributePreservesSerializedGenericTypeNames()
    {
        Assert.True(Read(typeof(LegacyRoot), out var names));
        var name = Assert.Single(names);
        Assert.Contains("GenericLeaf`1[[System.Int32,", name);
        var unqualified = PEClosedHierarchyMetadata.GetUnqualifiedMetadataName(name);
        Assert.EndsWith("]]", unqualified);
        Assert.Equal(typeof(GenericLeaf<int>), typeof(LegacyRoot).Assembly.GetType(unqualified));
    }

    [Fact]
    public void FrameworkMarkerDiscoversDirectChildren()
    {
        Assert.True(Read(typeof(BoundNode), out var names));
        Assert.Contains(typeof(BoundExpression).FullName, names);
        Assert.Contains(typeof(BoundStatement).FullName, names);
        Assert.DoesNotContain(typeof(BoundLiteralExpression).FullName, names);
    }

    [Fact]
    public void OrdinaryTypeHasNoClosedHierarchy()
    {
        Assert.False(Read(typeof(PEClosedHierarchyContractTests), out var names));
        Assert.Empty(names);
    }

    [Fact]
    public void MissingAssemblyReturnsFalse()
    {
        Assert.False(PEClosedHierarchyMetadata.TryReadTypeNames(typeof(LegacyRoot).GetTypeInfo(), null, out var names));
        Assert.Empty(names);
    }

    [Fact]
    public void MissingExplicitPathDoesNotReadDifferentRuntimeImage()
    {
        var assembly = AssemblyFor(typeof(LegacyRoot));
        MetadataSymbolFixture.Set(assembly, "get_AssemblyPath", Path.Combine(Path.GetTempPath(), Guid.NewGuid() + ".dll"));
        Assert.False(PEClosedHierarchyMetadata.TryReadTypeNames(typeof(LegacyRoot).GetTypeInfo(), assembly, out var names));
        Assert.Empty(names);
    }

    [Fact]
    public void FilteredMetadataFailureReturnsFalse()
    {
        var assembly = AssemblyFor(typeof(LegacyRoot));
        MetadataSymbolFixture.Set(assembly, "get_AssemblyPath", (Func<object?[]?, object?>)(_ => throw new IOException("Unavailable image")));
        Assert.False(PEClosedHierarchyMetadata.TryReadTypeNames(typeof(LegacyRoot).GetTypeInfo(), assembly, out var names));
        Assert.Empty(names);
    }

    [Fact]
    public void UnexpectedFailureIsNotSwallowed()
    {
        var assembly = AssemblyFor(typeof(LegacyRoot));
        MetadataSymbolFixture.Set(assembly, "get_AssemblyPath", (Func<object?[]?, object?>)(_ => throw new ArgumentException("Bad provider")));
        Assert.Throws<ArgumentException>(() => PEClosedHierarchyMetadata.TryReadTypeNames(typeof(LegacyRoot).GetTypeInfo(), assembly, out _));
    }

    [Theory]
    [InlineData("Example.Leaf", "Example.Leaf")]
    [InlineData("Example.Leaf, Example", "Example.Leaf")]
    [InlineData("Example.Leaf`1[[System.Int32, System.Private.CoreLib]], Example", "Example.Leaf`1[[System.Int32, System.Private.CoreLib]]")]
    [InlineData("Example.Leaf\\,Name, Example", "Example.Leaf\\,Name")]
    [InlineData("Example.Leaf[,,], Example", "Example.Leaf[,,]")]
    [InlineData("Example.Outer`1[[Example.Inner`1[[System.Int32, Core]], Inner]], Outer", "Example.Outer`1[[Example.Inner`1[[System.Int32, Core]], Inner]]")]
    public void OnlyTheOuterAssemblyQualificationIsRemoved(string serialized, string expected)
        => Assert.Equal(expected, PEClosedHierarchyMetadata.GetUnqualifiedMetadataName(serialized));

    private static bool Read(Type type, out ImmutableArray<string> names)
        => PEClosedHierarchyMetadata.TryReadTypeNames(type.GetTypeInfo(), AssemblyFor(type), out names);

    private static ReflectionAssemblySymbol AssemblyFor(Type type)
    {
        var symbol = MetadataSymbolFixture.Make<ReflectionAssemblySymbol>(SymbolKind.Assembly, "Fixture");
        MetadataSymbolFixture.Set(symbol, "get_AssemblyPath", null);
        MetadataSymbolFixture.Set(symbol, "GetAssemblyInfo", type.Assembly);
        return symbol;
    }

    [ClosedHierarchy(typeof(GenericLeaf<int>))]
    public abstract class LegacyRoot { }

    public sealed class GenericLeaf<T> : LegacyRoot { }
}
