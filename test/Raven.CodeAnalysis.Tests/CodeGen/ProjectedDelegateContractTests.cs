using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.CodeGen;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class ProjectedDelegateContractTests
{
    [Fact]
    public void OpenFuncClosesOverSixteenInputsAndItsResult()
    {
        var expected = typeof(Func<int, int, int, int, int, int, int, int,
            int, int, int, int, int, int, int, int, string>);
        var invoke = expected.GetMethod("Invoke")!;
        var actual = LambdaEmission.CloseOpenDelegate(expected.GetGenericTypeDefinition(), invoke);
        Assert.Same(expected, actual);
    }

    [Fact]
    public void ConstructorRetainsDefinitionAndForwardsReflectionMetadata()
    {
        var owner = typeof(Action<string[]>);
        var definition = typeof(Action<>).GetConstructors().Single();
        var projected = new ProjectedDelegateConstructorInfo(owner, definition);
        Assert.Same(projected.DeclaringType, projected.ReflectedType);
        Assert.Equal(owner.GetGenericArguments(), projected.DeclaringType.GetGenericArguments());
        Assert.True(projected.DeclaringType.IsConstructedGenericType);
        Assert.False(projected.DeclaringType.IsGenericTypeDefinition);
        Assert.False(projected.DeclaringType.ContainsGenericParameters);
        var generic = projected.DeclaringType.GetGenericTypeDefinition();
        Assert.True(generic.IsGenericTypeDefinition);
        Assert.Equal(typeof(Action<>), generic.GetGenericTypeDefinition());
        Assert.Same(definition, generic.GetMemberWithSameMetadataDefinitionAs(projected));
        Assert.Equal(definition.Name, projected.Name);
        Assert.Equal(definition.Module, projected.Module);
        Assert.Equal(definition.MetadataToken, projected.MetadataToken);
        Assert.Equal(definition.Attributes, projected.Attributes);
        Assert.Equal(definition.CallingConvention, projected.CallingConvention);
        Assert.Equal(definition.MethodHandle, projected.MethodHandle);
        Assert.Equal(definition.GetMethodImplementationFlags(), projected.GetMethodImplementationFlags());
        Assert.Equal(definition.GetParameters().Select(p => p.ParameterType), projected.GetParameters().Select(p => p.ParameterType));
        Assert.Equal(definition.GetCustomAttributes(false), projected.GetCustomAttributes(false));
        Assert.Equal(definition.GetCustomAttributes(typeof(ObsoleteAttribute), false), projected.GetCustomAttributes(typeof(ObsoleteAttribute), false));
        Assert.Equal(definition.IsDefined(typeof(ObsoleteAttribute), false), projected.IsDefined(typeof(ObsoleteAttribute), false));
        Assert.Throws<NotSupportedException>(() => projected.Invoke(BindingFlags.Default, null, null, null));
        Assert.Throws<NotSupportedException>(() => projected.Invoke(null, BindingFlags.Default, null, null, null));
        var invoke = typeof(Action<>).GetMethod("Invoke")!;
        Assert.Equal(invoke, generic.GetMemberWithSameMetadataDefinitionAs(invoke));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void EmittedElementTypeDelegateInvokeRetainsItsDefinition(bool array)
    {
        var builder = CreateTypeBuilder();
        var argument = array ? builder.MakeArrayType() : builder.MakePointerType();
        var owner = typeof(Func<,>).MakeGenericType(argument, typeof(int));
        var definition = typeof(Func<,>).GetMethod("Invoke")!;
        var original = TypeBuilder.GetMethod(owner, definition);
        var projected = ProjectedDelegateConstructorInfo.NormalizeInvoke(original);
        Assert.NotSame(original, projected);
        Assert.Equal(owner.GetGenericArguments(), projected.DeclaringType!.GetGenericArguments());
        Assert.Same(projected.DeclaringType, projected.ReflectedType);
        Assert.Equal(owner.ContainsGenericParameters, projected.DeclaringType.ContainsGenericParameters);
        Assert.Same(definition, projected.DeclaringType.GetGenericTypeDefinition().GetMemberWithSameMetadataDefinitionAs(projected));
        Assert.Equal(definition.ReturnType, projected.ReturnType);
        Assert.Equal(definition.ReturnParameter.ParameterType, projected.ReturnParameter.ParameterType);
        Assert.Equal(definition.GetParameters().Select(p => p.ParameterType), projected.GetParameters().Select(p => p.ParameterType));
        Assert.Equal(definition.GetGenericArguments(), projected.GetGenericArguments());
        Assert.Equal(definition.GetBaseDefinition(), projected.GetBaseDefinition());
        Assert.Equal(definition.MetadataToken, projected.MetadataToken);
        Assert.Equal(definition.Module, projected.Module);
        Assert.Equal(definition.Name, projected.Name);
        Assert.Equal(definition.Attributes, projected.Attributes);
        Assert.Equal(definition.CallingConvention, projected.CallingConvention);
        Assert.Equal(definition.GetMethodImplementationFlags(), projected.GetMethodImplementationFlags());
        Assert.Equal(definition.GetCustomAttributes(false), projected.GetCustomAttributes(false));
        Assert.Throws<NotSupportedException>(() => projected.Invoke(null, BindingFlags.Default, null, null, null));
    }

    [Fact]
    public void OrdinaryAndNonElementDelegateMethodsRetainIdentity()
    {
        var runtime = typeof(Action<int[]>).GetMethod("Invoke")!;
        Assert.Same(runtime, ProjectedDelegateConstructorInfo.NormalizeInvoke(runtime));
        var generic = typeof(Action<>).GetMethod("Invoke")!;
        Assert.Same(generic, ProjectedDelegateConstructorInfo.NormalizeInvoke(generic));
        var owner = typeof(Action<>).MakeGenericType(CreateTypeBuilder());
        var projected = TypeBuilder.GetMethod(owner, generic);
        Assert.Same(projected, ProjectedDelegateConstructorInfo.NormalizeInvoke(projected));
        var ordinary = typeof(object).GetMethod("ToString")!;
        Assert.Same(ordinary, ProjectedDelegateConstructorInfo.NormalizeInvoke(ordinary));
    }

    private static TypeBuilder CreateTypeBuilder()
        => AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("Projection" + Guid.NewGuid().ToString("N")), AssemblyBuilderAccess.Run)
            .DefineDynamicModule("Main").DefineType("Element", TypeAttributes.Public);
}
