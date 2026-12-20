using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class DelegateDefaultMetadataTests
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNetInvokePreservesDefaultsAfterDiscovery(bool nested)
    {
        const string signature = "public delegate Transform(value: int = 42, name: string? = null) -> int";
        var tree = SyntaxTree.ParseText(nested ? $"public class Container {{ {signature} }}" : signature);
        var compilation = Compilation.Create("DelegateDefaults", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var syntax = tree.GetRoot().DescendantNodes().OfType<DelegateDeclarationSyntax>().Single();
        var model = compilation.GetSemanticModel(tree);
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(syntax));
        var invoke = Assert.Single(symbol.GetMembers("Invoke").OfType<MethodSymbol>());
        Assert.DoesNotContain(model.GetDocumentDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.All(invoke.Parameters, p => Assert.True(p.IsOptional));
        Assert.Equal(42, invoke.Parameters[0].ExplicitDefaultValue);
        Assert.Null(invoke.Parameters[1].ExplicitDefaultValue);

        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        var type = loaded.Assembly.GetType(nested ? "Container+Transform" : "Transform")!;
        var parameters = type.GetMethod("Invoke")!.GetParameters();
        Assert.All(parameters, p => Assert.True(p.IsOptional && p.HasDefaultValue));
        Assert.Equal(42, parameters[0].DefaultValue);
        Assert.Null(parameters[1].DefaultValue);
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetDelegateCallUsesSignatureDefault()
    {
        var tree = SyntaxTree.ParseText("""
            public delegate Transform(value: int = 42) -> int
            public class Entry {
                static func Apply(callback: Transform) -> int => callback()
                static func Run() -> int => Apply(value => value)
            }
            """);
        var compilation = Compilation.Create("DelegateCall", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        Assert.Equal(42, loaded.Assembly.GetType("Entry")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrDelegateDefaultSurvivesDiscoveryWithHostReferences()
    {
        var tree = SyntaxTree.ParseText("delegate Transform(value: int = 42) -> int");
        var compilation = Compilation.Create("NativeDelegate", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDocumentDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(
            tree.GetRoot().DescendantNodes().OfType<DelegateDeclarationSyntax>().Single()));
        var invoke = Assert.Single(symbol.GetMembers("Invoke").OfType<MethodSymbol>());
        var parameter = Assert.Single(invoke.Parameters);
        Assert.True(parameter.IsOptional);
        Assert.Equal(42, parameter.ExplicitDefaultValue);
    }
}
