using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class TypeParameterConstructionTests
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetInvokesTheActualConstructorForClosedArguments()
    {
        const string source = """
            class Factory {
                static func Create<T>() -> T where T: new() => T()
                static func Value<T>() -> T where T: struct => T()
            }
            """;
        var compilation = Compile(source);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var factory = Assembly.Load(image.ToArray()).GetType("Factory", throwOnError: true)!;
        var create = factory.GetMethod("Create")!;
        var value = factory.GetMethod("Value")!;
        var first = create.MakeGenericMethod(typeof(List<int>)).Invoke(null, null);
        Assert.IsType<List<int>>(first);
        Assert.NotSame(first, create.MakeGenericMethod(typeof(List<int>)).Invoke(null, null));
        Assert.Equal(0, create.MakeGenericMethod(typeof(int)).Invoke(null, null));
        Assert.Equal(42, Assert.IsType<Marker>(value.MakeGenericMethod(typeof(Marker)).Invoke(null, null)).Number);
    }

    public readonly struct Marker()
    {
        public int Number { get; } = 42;
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetCallPreservesTheDeclaredTypeParameter()
    {
        var compilation = Compile("class Factory { static func Make<T>() -> T where T: new() => T() }");
        var tree = compilation.SyntaxTrees.Single();
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var parameter = Assert.IsAssignableFrom<TypeParameterSymbol>(model.GetTypeInfo(call).Type);
        Assert.Equal("T", parameter.Name);
        Assert.Equal("Make", parameter.DeclaringMethodParameterOwner?.Name);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("func Make<T>() -> T => T()")]
    [InlineData("func Make<T>() -> T where T: class => T()")]
    [InlineData("func Make<T>() -> T where T: new() => T(1)")]
    public void ATypeParameterRequiresAParameterlessConstructor(string declaration)
    {
        var errors = Compile($"class Factory {{ static {declaration} }}")
            .GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal("RAV1501", Assert.Single(errors).Id);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetConstructsTheEnclosingTypesParameter()
    {
        const string source = """
            class Factory<T> where T: new() {
                static func Make() -> T => T()
            }
            """;
        var compilation = Compile(source);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var factory = Assembly.Load(image.ToArray()).GetType("Factory`1", throwOnError: true)!.MakeGenericType(typeof(Marker));
        Assert.Equal(42, Assert.IsType<Marker>(factory.GetMethod("Make")!.Invoke(null, null)).Number);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void ATypeParameterInitializerCannotBeSilentlyDiscarded()
    {
        var compilation = Compile("class Factory { static func Make<T>() -> T where T: new() => T() { Count = 1 } }");
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAVT010");
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrDoesNotSubstituteTheDotNetActivator()
    {
        var tree = SyntaxTree.ParseText("class Factory { static func Make<T>() -> T where T: new() => T() }");
        var compilation = Compilation.Create("native", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR)
                .WithMetadataImportOptions(new MetadataImportOptions()));
        Assert.Contains(compilation.GetSemanticModel(tree).GetDiagnostics(), diagnostic => diagnostic.Id == "RAVT009");
    }

    private static Compilation Compile(string source)
        => Compilation.Create("generic_construction", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
}
