using System.Reflection;

using Mono.Cecil;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public partial class TargetCoreSelectionTests
{
    private static Compilation Create(CompilationOptions options)
    {
        var references = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"));
        return Compilation.Create("SelectedCore", [SyntaxTree.ParseText("""
            class Example {
                static func Echo(value: string) -> string { return value }
            }
            """)], references.Select(MetadataReference.CreateFromFile).ToArray(), options);
    }

    private static CompilationOptions Options => new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
        .WithMetadataImportOptions(new MetadataImportOptions("System.Runtime"))
        .WithTargetCoreAssemblyName("System.Runtime");

    [Fact]
    public void SharedPrimitiveCallableSignaturesUseSelectedCore()
    {
        var references = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"));
        var compilation = Compilation.Create("PrimitiveCore", [SyntaxTree.ParseText("""
            public static class Example {
                public static func Echo(value: int) -> int { let copy = value; return copy }
                public static func Wide(value: long) -> long { let copy = value; return copy }
                public static func Text(value: string) -> string { let copy = value; return copy }
                public static func Flag(value: bool) -> bool { let copy = value; return copy }
                public static func Notify(value: int) { }
            }
            """)], references.Select(MetadataReference.CreateFromFile).ToArray(), Options.WithOptimizationLevel(OptimizationLevel.Release));
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        output.Position = 0;
        using var assembly = AssemblyDefinition.ReadAssembly(output);
        var methods = assembly.MainModule.GetType("Example").Methods.Where(m => m.Name is "Echo" or "Notify" or "Wide" or "Flag" or "Text").ToArray();
        Assert.Equal(5, methods.Length);
        foreach (var method in methods)
        {
            Assert.Equal("System.Runtime", method.ReturnType.Scope.Name);
            Assert.Equal("System.Runtime", Assert.Single(method.Parameters).ParameterType.Scope.Name);
            if (method.Name != "Notify")
            {
                var local = Assert.Single(method.Body.Variables);
                Assert.Equal("System.Runtime", local.VariableType.Scope.Name);
                Assert.Equal(method.ReturnType.FullName, local.VariableType.FullName);
            }
        }
        Assert.DoesNotContain(assembly.MainModule.AssemblyReferences, reference => reference.Name == "System.Private.CoreLib");
    }

    [Fact]
    public void NormalEmitUsesTheSelectedTargetCoreAndOptionCopiesPreserveIt()
    {
        var options = Options.WithRunAnalyzers(false).WithAllowArrayCovariance(false)
            .WithOutputKind(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(OptimizationLevel.Release);
        Assert.Equal("System.Runtime", options.TargetCoreAssemblyName);
        var compilation = Create(options);
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        output.Position = 0;
        using var image = AssemblyDefinition.ReadAssembly(output);
        var method = image.MainModule.GetType("Example").Methods.Single(m => m.Name == "Echo");
        Assert.Equal("System.Runtime", method.ReturnType.Scope.Name);
        Assert.Equal("System.Runtime", method.Parameters[0].ParameterType.Scope.Name);
        Assert.DoesNotContain(image.MainModule.AssemblyReferences, r => r.Name == "System.Private.CoreLib");
    }

    [Theory]
    [InlineData(null)]
    [InlineData("Other.Core")]
    public void InconsistentMetadataAndEmissionSelectionIsDiagnosedBeforeWriting(string? metadataCore)
    {
        var compilation = Create(Options.WithMetadataImportOptions(metadataCore is null ? null : new MetadataImportOptions("System.Runtime"))
            .WithTargetCoreAssemblyName(metadataCore == "Other.Core" ? "Other.Core" : "System.Runtime"));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAVT003");
        using var output = new MemoryStream();
        Assert.False(compilation.Emit(output).Success);
        Assert.Equal(0, output.Length);
    }

    [Fact]
    public void ExplicitEmitOptionsCannotSilentlyOverrideTheProjectCore()
    {
        var compilation = Create(Options);
        using var output = new MemoryStream();
        var result = compilation.Emit(output, null, new EmitOptions(new AssemblyName("Other.Core")));
        Assert.False(result.Success);
        Assert.Contains(result.Diagnostics, d => d.Id == "RAVT003");
        Assert.Equal(0, output.Length);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void EmitPreservesSemanticDiagnosticsAndReportsBackendOutcome(bool conflictingCore)
    {
        var compilation = Create(Options);
        var warning = Diagnostic.Create(DiagnosticDescriptor.Create(
            "TEST001", "Test warning", "", "", "Semantic warning", "test", DiagnosticSeverity.Warning, true),
            Location.None);
        using var output = new MemoryStream();
        using var debugOutput = new MemoryStream();
        var result = compilation.Emit(output, conflictingCore ? debugOutput : null,
            diagnostics: [warning], emitOptions: conflictingCore ? new EmitOptions(new AssemblyName("Other.Core")) : null);

        Assert.Equal(!conflictingCore, result.Success);
        Assert.Same(warning, result.Diagnostics[0]);
        Assert.Equal(conflictingCore ? 2 : 1, result.Diagnostics.Length);
        if (conflictingCore)
        {
            Assert.Equal("RAVT003", result.Diagnostics[1].Id);
            Assert.Equal(0, output.Length);
            Assert.Equal(0, debugOutput.Length);
        }
        else
        {
            Assert.True(output.Length > 0);
        }
        Assert.True(output.CanWrite);
        Assert.True(debugOutput.CanWrite);
    }

    [Fact]
    public void ClearingTheSelectionPreservesIndependentMetadataImportPolicy()
    {
        var options = Options.WithTargetCoreAssemblyName(null);
        Assert.Null(options.TargetCoreAssemblyName);
        Assert.Equal("System.Runtime", options.MetadataImportOptions!.CoreAssemblyName);
        using var output = new MemoryStream();
        Assert.True(Create(options).Emit(output).Success);
    }
}
