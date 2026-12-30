using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class ExtensionPropertyReflectionContractTests
{
    [Fact]
    public void PairsMatchingReceiverIndexAndValueSignatures()
    {
        var type = CreateType(builder =>
        {
            Define(builder, "get_Item", typeof(string), [typeof(object), typeof(int)]);
            Define(builder, "set_Item", typeof(void), [typeof(object), typeof(int), typeof(string)]);
        });
        var group = Assert.Single(ExtensionPropertyReflection.GroupByAccessorConvention(type));
        Assert.Equal("Item", group.Name);
        Assert.Equal("get_Item", group.GetMethod!.Name);
        Assert.Equal("set_Item", group.SetMethod!.Name);
    }

    [Theory]
    [InlineData("receiver")]
    [InlineData("index")]
    [InlineData("value")]
    [InlineData("prefix")]
    [InlineData("array-rank")]
    [InlineData("byref")]
    public void DifferentSignaturesRemainSeparate(string difference)
    {
        var type = CreateType(builder =>
        {
            var getterReceiver = difference == "array-rank" ? typeof(int[]) : typeof(object);
            var setterReceiver = difference switch
            {
                "receiver" => typeof(string),
                "array-rank" => typeof(int[,]),
                "byref" => typeof(object).MakeByRefType(),
                _ => typeof(object)
            };
            Define(builder, "get_Item", typeof(string), [getterReceiver, typeof(int)]);
            Define(builder, difference == "prefix" ? "IFoo.set_Item" : "set_Item", typeof(void),
                [setterReceiver, difference == "index" ? typeof(long) : typeof(int), difference == "value" ? typeof(int) : typeof(string)]);
        });
        var groups = ExtensionPropertyReflection.GroupByAccessorConvention(type);
        Assert.Equal(2, groups.Count);
        Assert.Single(groups, group => group.GetMethod is not null && group.SetMethod is null);
        Assert.Single(groups, group => group.GetMethod is null && group.SetMethod is not null);
    }

    [Fact]
    public void GenericAccessorsPairByOrdinalRatherThanParameterName()
    {
        var type = CreateType(builder =>
        {
            var getter = builder.DefineMethod("get_Value", AccessorAttributes);
            var getType = getter.DefineGenericParameters("T")[0];
            getter.SetReturnType(getType);
            getter.SetParameters(typeof(List<>).MakeGenericType(getType));
            ThrowBody(getter);
            var setter = builder.DefineMethod("set_Value", AccessorAttributes);
            var setType = setter.DefineGenericParameters("U")[0];
            setter.SetReturnType(typeof(void));
            setter.SetParameters(typeof(List<>).MakeGenericType(setType), setType);
            ThrowBody(setter);
        });
        var group = Assert.Single(ExtensionPropertyReflection.GroupByAccessorConvention(type));
        Assert.NotNull(group.GetMethod);
        Assert.NotNull(group.SetMethod);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GenericArityAndParameterOwnerRemainDistinct(bool differentOwner)
    {
        var type = CreateType(builder =>
        {
            var ownerType = builder.DefineGenericParameters("TOwner")[0];
            var getter = builder.DefineMethod("get_Value", AccessorAttributes);
            getter.DefineGenericParameters("T");
            getter.SetReturnType(differentOwner ? ownerType : typeof(int));
            getter.SetParameters(typeof(object));
            ThrowBody(getter);
            var setter = builder.DefineMethod("set_Value", AccessorAttributes);
            var parameters = setter.DefineGenericParameters(differentOwner ? ["U"] : ["U", "V"]);
            setter.SetReturnType(typeof(void));
            setter.SetParameters(typeof(object), differentOwner ? parameters[0] : typeof(int));
            ThrowBody(setter);
        });
        var groups = ExtensionPropertyReflection.GroupByAccessorConvention(type);
        Assert.Equal(2, groups.Count);
        Assert.Single(groups, group => group.GetMethod is not null && group.SetMethod is null);
        Assert.Single(groups, group => group.GetMethod is null && group.SetMethod is not null);
    }

    [Fact]
    public void IgnoresMethodsWithoutAccessorShape()
    {
        var type = CreateType(builder =>
        {
            Define(builder, "get_Ordinary", typeof(int), [typeof(object)], MethodAttributes.Public | MethodAttributes.Static);
            Define(builder, "get_Instance", typeof(int), [typeof(object)], MethodAttributes.Public | MethodAttributes.SpecialName);
            Define(builder, "get_NoReceiver", typeof(int), []);
            Define(builder, "set_NoValue", typeof(void), [typeof(object)]);
            Define(builder, "other_Name", typeof(int), [typeof(object)]);
        });
        Assert.Empty(ExtensionPropertyReflection.GroupByAccessorConvention(type));
    }

    [Fact]
    public void ExplicitPrefixIsRemovedFromDisplayNameAndPaired()
    {
        var type = CreateType(builder =>
        {
            Define(builder, "IFoo.get_Value", typeof(int), [typeof(object)]);
            Define(builder, "IFoo.set_Value", typeof(void), [typeof(object), typeof(int)]);
        });
        var group = Assert.Single(ExtensionPropertyReflection.GroupByAccessorConvention(type));
        Assert.Equal("Value", group.Name);
        Assert.NotNull(group.GetMethod);
        Assert.NotNull(group.SetMethod);
    }

    [Fact]
    public void GroupRecordPreservesValueEquality()
    {
        var type = CreateType(builder => Define(builder, "get_Value", typeof(int), [typeof(object)]));
        var group = Assert.Single(ExtensionPropertyReflection.GroupByAccessorConvention(type));
        var equal = new ExtensionPropertyReflection.ExtensionPropertyGroup(group.Name, group.GetMethod, null);
        Assert.Equal(group, equal);
        Assert.True(group == equal);
        Assert.Equal(group.GetHashCode(), equal.GetHashCode());
        Assert.NotEqual(group, equal with { Name = "Other" });
    }

    private const MethodAttributes AccessorAttributes = MethodAttributes.Public | MethodAttributes.Static | MethodAttributes.SpecialName;

    private static System.Reflection.TypeInfo CreateType(Action<TypeBuilder> populate)
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("ExtensionProperties" + Guid.NewGuid().ToString("N")), AssemblyBuilderAccess.Run);
        var builder = assembly.DefineDynamicModule("test").DefineType("Container", TypeAttributes.Public);
        populate(builder);
        return builder.CreateTypeInfo()!;
    }

    private static void Define(TypeBuilder builder, string name, Type result, Type[] parameters, MethodAttributes attributes = AccessorAttributes)
    {
        ThrowBody(builder.DefineMethod(name, attributes, result, parameters));
    }

    private static void ThrowBody(MethodBuilder method)
    {
        // These fixtures exercise metadata grouping, not method execution.
        var generator = method.GetILGenerator();
        generator.Emit(OpCodes.Ldnull);
        generator.Emit(OpCodes.Throw);
    }
}
