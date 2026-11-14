using System.Reflection;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEOverloadPriorityContractTests
{
    [Theory]
    [InlineData(nameof(Host.Positive), true, 4)]
    [InlineData(nameof(Host.Negative), true, -3)]
    [InlineData(nameof(Host.Zero), true, 0)]
    [InlineData(nameof(Host.Ordinary), false, 0)]
    public void ReadsDeclaredPriority(string name, bool expectedFound, int expectedPriority)
    {
        Assert.Equal(expectedFound, PEOverloadPriority.TryRead(typeof(Host).GetMethod(name)!, out var priority));
        Assert.Equal(expectedPriority, priority);
    }

    [Fact]
    public void OverrideUsesBaseDefinition()
    {
        Assert.True(PEOverloadPriority.TryRead(typeof(Derived).GetMethod(nameof(Host.Positive))!, out var priority));
        Assert.Equal(4, priority);
    }

    [Fact]
    public void NewSlotUsesOwnDefinition()
    {
        Assert.True(PEOverloadPriority.TryRead(typeof(Derived).GetMethod(nameof(Host.Negative))!, out var priority));
        Assert.Equal(7, priority);
    }

    [Fact]
    public void ConstructorWithoutAttributeReturnsFalseAndResetsOutput()
    {
        var priority = 42;
        Assert.False(PEOverloadPriority.TryRead(typeof(Host).GetConstructor(Type.EmptyTypes)!, out priority));
        Assert.Equal(0, priority);
    }

    [Theory]
    [InlineData(nameof(Host.Negative), true, 7)]
    [InlineData(nameof(Host.Positive), false, 0)]
    public void MetadataOnlyContextReadsNewSlotAndFallsBackForUnsupportedOverride(
        string name, bool expectedFound, int expectedPriority)
    {
        var paths = ((string)AppContext.GetData("TRUSTED_PLATFORM_ASSEMBLIES")!).Split(Path.PathSeparator);
        var assemblyPath = typeof(Derived).Assembly.Location;
        using var context = new MetadataLoadContext(new PathAssemblyResolver(paths.Append(assemblyPath)));
        var type = context.LoadFromAssemblyPath(assemblyPath).GetType(typeof(Derived).FullName!)!;

        Assert.Equal(expectedFound, PEOverloadPriority.TryRead(type.GetMethod(name)!, out var priority));
        Assert.Equal(expectedPriority, priority);
    }

    public class Host
    {
        [OverloadResolutionPriority(4)]
        public virtual void Positive() { }

        [OverloadResolutionPriority(-3)]
        public virtual void Negative() { }

        [OverloadResolutionPriority(0)]
        public static void Zero() { }

        public static void Ordinary() { }
    }

    public class Derived : Host
    {
        public override void Positive() { }

        [OverloadResolutionPriority(7)]
        public new virtual void Negative() { }
    }
}
