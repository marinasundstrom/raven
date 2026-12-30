using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen.Patterns;

public sealed class ArrayLengthPropertyPatternTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("object?", "byte[] { Length: > 0 } bytes")]
    [InlineData("byte[]?", "{ Length: > 0 } bytes")]
    [InlineData("System.Array?", "{ Length: > 0 } bytes")]
    public void DotNetArrayLengthCapturePreservesNullAndLengthChecks(string input, string pattern)
    {
        var (compilation, _, _) = Create(input, pattern, TargetPlatform.DotNet);
        using var output = new MemoryStream();
        var emitted = compilation.Emit(output);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, TestMetadataReferences.Default);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Read")!;
        Assert.Equal(-1, method.Invoke(null, [null]));
        Assert.Equal(-1, method.Invoke(null, [Array.Empty<byte>()]));
        Assert.Equal(3, method.Invoke(null, [new byte[] { 1, 2, 3 }]));
        if (input == "object?") Assert.Equal(-1, method.Invoke(null, ["wrong type"]));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetPortableArrayLengthPatternRespectsTargetCapabilities()
        => VerifyPortable(TargetPlatform.DotNet);

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrPortableArrayLengthPatternRespectsTargetCapabilities()
        => VerifyPortable(TargetPlatform.NeoCLR);

    private static void VerifyPortable(TargetPlatform target)
    {
        // Binding/lowering with host references, not native runtime execution.
        var (compilation, syntax, model) = Create("byte[]?", "{ Length: > 0 } bytes", target);
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(syntax));
        var capabilities = Capabilities(true);
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
        var withoutLength = Capabilities(false);
        Assert.True(SourceCallablePlan.TryCreate(method, out var limited, withoutLength));
        Assert.False(limited!.TryLowerBody(compilation, _ => false, out _, out var rejected, withoutLength));
        Assert.NotNull(rejected);
    }

    private static EmissionCapabilities Capabilities(bool length) => new(
        Enum.GetValues<EmissionPrimitiveType>(),
        Enum.GetValues<LinearInstructionKind>().Where(kind => length || kind != LinearInstructionKind.ArrayLength),
        Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
        allowsArrays: true, allowsRootClassLocals: true, allowsRootClassSignatures: true,
        allowsManagedReferences: true, allowsCasePatterns: true);

    private static (Compilation Compilation, MethodDeclarationSyntax Syntax, SemanticModel Model) Create(string input, string pattern, TargetPlatform target)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                static func Read(value: {{input}}) -> int {
                    if let {{pattern}} = value {
                        return bytes.Length
                    }
                    return -1
                }
            }
            """);
        var compilation = Compilation.Create("ArrayLengthPattern", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        Assert.DoesNotContain(compilation.GetSemanticModel(tree).GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        return (compilation, tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single(), compilation.GetSemanticModel(tree));
    }
}
