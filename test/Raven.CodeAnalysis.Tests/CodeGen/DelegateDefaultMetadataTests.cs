using System;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class DelegateDefaultMetadataTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet_FixedLengthsRemainDistinctAcrossSignatureSlotsAndEmissions()
    {
        var tree = SyntaxTree.ParseText("public delegate Resize(left: int[2], right: int[3]) -> int[5]");
        var compilation = Compilation.Create("FixedLengths", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        for (var pass = 0; pass < 2; pass++)
        {
            using var output = new MemoryStream();
            var result = compilation.Emit(output);
            Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
            var invoke = loaded.Assembly.GetType("Resize")!.GetMethod("Invoke")!;
            var lengths = invoke.GetParameters().Append(invoke.ReturnParameter).Select(parameter =>
            {
                var length = Assert.Single(parameter.CustomAttributes,
                    attribute => attribute.AttributeType.FullName == "System.Runtime.CompilerServices.FixedLengthArrayAttribute");
                return Assert.IsType<int>(Assert.Single(length.ConstructorArguments).Value);
            });
            Assert.Equal([2, 3, 5], lengths);
        }
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData("string?")]
    [InlineData("(key: int, name: string?)")]
    [InlineData("int[3]")]
    public void DotNet_InvokePreservesSignatureMetadata(string signature)
    {
        var tree = SyntaxTree.ParseText($"public delegate Echo(value: {signature}) -> {signature}");
        var compilation = Compilation.Create("DelegateSignature", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        var invoke = loaded.Assembly.GetType("Echo")!.GetMethod("Invoke")!;
        var context = new NullabilityInfoContext();
        foreach (var parameter in new[] { Assert.Single(invoke.GetParameters()), invoke.ReturnParameter })
        {
            switch (signature)
            {
                case "string?":
                    Assert.Equal(NullabilityState.Nullable, context.Create(parameter).ReadState);
                    break;
                case "int[3]":
                    var length = Assert.Single(parameter.CustomAttributes,
                        a => a.AttributeType.FullName == "System.Runtime.CompilerServices.FixedLengthArrayAttribute");
                    Assert.Equal(3, Assert.Single(length.ConstructorArguments).Value);
                    break;
                default:
                    var names = parameter.GetCustomAttribute<TupleElementNamesAttribute>();
                    Assert.NotNull(names);
                    Assert.Equal(["key", "name"], names.TransformNames);
                    Assert.Equal(NullabilityState.Nullable, context.Create(parameter).GenericTypeArguments[1].ReadState);
                    break;
            }
        }
    }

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
