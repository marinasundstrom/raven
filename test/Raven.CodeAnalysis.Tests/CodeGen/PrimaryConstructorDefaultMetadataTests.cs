using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class PrimaryConstructorDefaultMetadataTests
{
    [Theory]
    [InlineData("class", false)]
    [InlineData("class", true, false)]
    [InlineData("class", true)]
    [InlineData("record class", false)]
    [InlineData("record class", true)]
    [InlineData("record struct", false)]
    [InlineData("record struct", true)]
    public void DiagnosticsBeforeEmitPreserveDefaults(string declaration, bool documentDiagnostics, bool queryDefaults = true)
    {
        var tree = SyntaxTree.ParseText($$"""
            {{declaration}} Data(val Enabled: bool = false, val Count: int = 7,
                val Text: string? = null, val Reset: int = default) {}
            """, path: "Data.rvn");
        var compilation = Compilation.Create("PrimaryDefaults", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var diagnostics = documentDiagnostics ? model.GetDocumentDiagnostics() : model.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        if (queryDefaults)
        {
            foreach (var parameter in tree.GetRoot().DescendantNodes().OfType<ParameterSyntax>())
            {
                var info = model.GetTypeInfo(parameter.DefaultValue!.Value);
                Assert.NotNull(info.Type);
                Assert.NotEqual(TypeKind.Error, info.Type.TypeKind);
            }
        }

        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        var type = loaded.Assembly.GetType("Data")!;
        var constructor = type.GetConstructors().Single(constructor => constructor.GetParameters().Length == 4);
        var parameters = constructor.GetParameters();
        Assert.All(parameters, parameter => Assert.True(parameter.IsOptional && parameter.HasDefaultValue));
        Assert.Equal(new object?[] { false, 7, null, 0 }, parameters.Select(parameter => parameter.DefaultValue));

        var instance = constructor.Invoke([Type.Missing, Type.Missing, Type.Missing, Type.Missing]);
        Assert.Equal(false, type.GetProperty("Enabled")!.GetValue(instance));
        Assert.Equal(7, type.GetProperty("Count")!.GetValue(instance));
        Assert.Null(type.GetProperty("Text")!.GetValue(instance));
        Assert.Equal(0, type.GetProperty("Reset")!.GetValue(instance));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void UnionCaseDefaultsSurviveDiagnosticQueries(bool documentDiagnostics)
    {
        var tree = SyntaxTree.ParseText("union Payload { case Item(value: int = 7) }", path: "Payload.rvn");
        var compilation = Compilation.Create("UnionDefaults", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var diagnostics = documentDiagnostics ? model.GetDocumentDiagnostics() : model.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var parameterSyntax = tree.GetRoot().DescendantNodes().OfType<ParameterSyntax>().Single();
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(parameterSyntax.DefaultValue!.Value).Type?.SpecialType);

        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        var caseType = loaded.Assembly.GetTypes().Single(type => type.Name == "Item");
        var constructor = caseType.GetConstructors().Single(constructor => constructor.GetParameters().Length == 1);
        var parameter = Assert.Single(constructor.GetParameters());
        Assert.True(parameter.IsOptional && parameter.HasDefaultValue);
        Assert.Equal(7, parameter.DefaultValue);
        Assert.NotNull(constructor.Invoke([Type.Missing]));
    }
}

[Trait("Target", "NeoCLR")]
public sealed class NeoClrParameterDefaultBindingTests
{
    [Fact]
    public void NeoClrSemanticDefaultsWithHostReferencesSurviveDocumentDiagnostics()
    {
        var tree = SyntaxTree.ParseText("class Data(value: int = 7) {}", path: "Data.rvn");
        var compilation = Compilation.Create("NeoClrDefaults", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        // Host references exercise the shared binder, not native metadata or execution.
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDocumentDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var parameterSyntax = tree.GetRoot().DescendantNodes().OfType<ParameterSyntax>().Single();
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(parameterSyntax.DefaultValue!.Value).Type?.SpecialType);
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var parameter = compilation.GetTypeByMetadataName("Data")!.Constructors.Single().Parameters.Single();
        Assert.True(parameter.HasExplicitDefaultValue);
        Assert.Equal(7, parameter.ExplicitDefaultValue);
    }
}
