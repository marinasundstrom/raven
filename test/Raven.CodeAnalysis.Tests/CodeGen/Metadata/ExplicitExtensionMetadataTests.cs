using System.Reflection;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Semantics.Tests;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ExplicitExtensionMetadataTests : CompilationTestBase
{
    [Theory]
    [InlineData("Describe")]
    [InlineData("get_Size")]
    public void DotNet_ExtensionImplementationHasOneMarker(string methodName)
    {
        using var loaded = EmitExtensions();
        var container = loaded.Assembly.GetType("ListHelpers", throwOnError: true)!;
        var method = container.GetMethod(methodName)!;
        var marker = Assert.Single(method.CustomAttributes, a => a.AttributeType.Name == "ExtensionMarkerAttribute");
        var markerName = Assert.IsType<string>(Assert.Single(marker.ConstructorArguments).Value);
        var group = Assert.Single(container.GetNestedTypes());
        Assert.NotNull(group.GetNestedType(markerName));
    }

    [Fact]
    public void DotNet_ExtensionGroupExposesPropertyAndReceiverMarker()
    {
        using var loaded = EmitExtensions();
        var container = loaded.Assembly.GetType("ListHelpers", throwOnError: true)!;
        Assert.Null(container.GetProperty("Size"));
        var group = Assert.Single(container.GetNestedTypes());
        var property = Assert.IsAssignableFrom<PropertyInfo>(group.GetProperty("Size"));
        Assert.Equal(typeof(int), property.PropertyType);
        Assert.Equal(group.GetMethod("get_Size"), property.GetMethod);
        Assert.Null(property.SetMethod);
        var marker = Assert.Single(property.CustomAttributes, a =>
            a.AttributeType.FullName == "System.Runtime.CompilerServices.ExtensionMarkerAttribute");
        Assert.Equal(Assert.Single(group.GetNestedTypes()).Name, Assert.Single(marker.ConstructorArguments).Value);
    }

    [Fact]
    public void DotNet_ExtensionGroupPreservesOptionalParameterAndReturn()
    {
        using var loaded = EmitExtensions();
        var container = loaded.Assembly.GetType("ListHelpers", throwOnError: true)!;
        var group = Assert.Single(container.GetNestedTypes());
        var method = group.GetMethod("Describe")!;
        Assert.False(method.IsStatic);
        Assert.Equal("T", Assert.Single(group.GetGenericArguments()).Name);
        Assert.Equal("U", Assert.Single(method.GetGenericArguments()).Name);
        var parameters = method.GetParameters();
        Assert.Equal(["other", "name"], parameters.Select(p => p.Name));
        Assert.Equal(method.GetGenericArguments()[0], parameters[0].ParameterType);
        Assert.True(parameters[1].IsOptional);
        Assert.True(parameters[1].HasDefaultValue);
        Assert.Null(parameters[1].DefaultValue);
        var context = new NullabilityInfoContext();
        Assert.Equal(NullabilityState.Nullable, context.Create(parameters[1]).ReadState);
        Assert.Equal(NullabilityState.Nullable, context.Create(method.ReturnParameter).ReadState);
    }

    [Fact]
    public void DotNet_GenericMarkerOwnsReceiverParameters()
    {
        using var loaded = EmitExtensions();
        var container = loaded.Assembly.GetType("ListHelpers", throwOnError: true)!;
        var group = Assert.Single(container.GetNestedTypes());
        var marker = Assert.Single(group.GetNestedTypes());
        var parameter = Assert.Single(marker.GetGenericArguments());
        Assert.Equal(marker, parameter.DeclaringType);
        Assert.Equal("T", parameter.Name);
        var signature = marker.GetMethod("<Extension>$")!;
        var receiver = Assert.Single(signature.GetParameters());
        Assert.Equal(typeof(List<>), receiver.ParameterType.GetGenericTypeDefinition());
        Assert.Equal(parameter, Assert.Single(receiver.ParameterType.GetGenericArguments()));

        var closed = marker.MakeGenericType(typeof(int));
        Assert.Equal(typeof(List<int>), Assert.Single(closed.GetMethod("<Extension>$")!.GetParameters()).ParameterType);
    }

    private TestAssemblyLoader.LoadedAssembly EmitExtensions()
    {
        var (compilation, _) = CreateCompilation("""
            import System.Collections.Generic.*
            public extension ListHelpers<T> for List<T> {
                public func Describe<U>(other: U, name: string? = null) -> string? => name
                public val Size: int => self.Count
            }
            """);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        return TestAssemblyLoader.LoadFromStream(image, compilation.References);
    }

    [Theory]
    [InlineData("")]
    [InlineData("[System.Runtime.CompilerServices.ExtensionAttribute]")]
    public void AttributedMethodMarksPartialContainerExactlyOnce(string containerAttribute)
    {
        var (compilation, _) = CreateCompilation($$"""
        {{containerAttribute}}
        public static partial class Helpers {
            static func Ordinary() -> int => 0
        }
        public static partial class Helpers {
            [System.Runtime.CompilerServices.ExtensionAttribute]
            static func Twice(value: int) -> int => value * 2
        }
        public static class OrdinaryHelpers {
            static func Identity(value: int) -> int => value
        }
        """);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var helpers = loaded.Assembly.GetType("Helpers")!;
        Assert.Single(helpers.GetCustomAttributes(typeof(ExtensionAttribute), false));
        Assert.Single(helpers.GetMethod("Twice")!.GetCustomAttributes(typeof(ExtensionAttribute), false));
        Assert.Empty(helpers.GetMethod("Ordinary")!.GetCustomAttributes(typeof(ExtensionAttribute), false));
        Assert.Empty(loaded.Assembly.GetType("OrdinaryHelpers")!.GetCustomAttributes(typeof(ExtensionAttribute), false));
        Assert.Equal(42, helpers.GetMethod("Twice")!.Invoke(null, [21]));
    }
}
