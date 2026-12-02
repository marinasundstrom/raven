using System.Reflection;
using System.Runtime.CompilerServices;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class ClosedHierarchyAttributeContractTests
{
    [Fact]
    public void ConstructorRetainsTheSuppliedPermittedTypes()
    {
        Type[] permitted = [typeof(string), typeof(int)];
        var attribute = new ClosedHierarchyAttribute(permitted);

        Assert.Same(permitted, attribute.PermittedTypes);
        Assert.Empty(new ClosedHierarchyAttribute().PermittedTypes);
        Assert.Equal(permitted, new ClosedHierarchyAttribute(typeof(string), typeof(int)).PermittedTypes);
    }

    [Fact]
    public void MetadataPreservesTheAttributeContract()
    {
        var type = typeof(ClosedHierarchyAttribute);
        Assert.True(type.IsPublic);
        Assert.True(type.IsSealed);
        Assert.False(type.IsAbstract);
        Assert.Equal(typeof(Attribute), type.BaseType);

        var constructor = Assert.Single(type.GetConstructors());
        var parameter = Assert.Single(constructor.GetParameters());
        Assert.Equal("permittedTypes", parameter.Name);
        Assert.Equal(typeof(Type[]), parameter.ParameterType);
        Assert.NotNull(parameter.GetCustomAttribute<ParamArrayAttribute>());
        Assert.Null(type.GetProperty(nameof(ClosedHierarchyAttribute.PermittedTypes))!.SetMethod);

        var usage = type.GetCustomAttribute<AttributeUsageAttribute>()!;
        Assert.Equal(AttributeTargets.Class | AttributeTargets.Interface, usage.ValidOn);
        Assert.False(usage.Inherited);
        Assert.False(usage.AllowMultiple);
    }
}
