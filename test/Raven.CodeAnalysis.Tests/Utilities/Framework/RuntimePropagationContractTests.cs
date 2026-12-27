using Raven.CodeAnalysis.Syntax;

using System.Reflection.Metadata;
using System.Reflection.PortableExecutable;

namespace Raven.CodeAnalysis.Tests;

public class RuntimePropagationContractTests
{
    [Theory]
    [InlineData("ref-factory", false, false)]
    [InlineData("selected", true, false)]
    [InlineData("default", false, false)]
    [InlineData("wrong-assembly", false, false)]
    [InlineData("wrong-name", false, false)]
    [InlineData("missing-extraction", false, false)]
    [InlineData("selected", true, true)]
    [InlineData("default", false, true)]
    [InlineData("wrong-assembly", false, true)]
    [InlineData("wrong-name", false, true)]
    [InlineData("missing-extraction", false, true)]
    public void TargetSelectionIsExplicitAndDoesNotFallBack(string scenario, bool accepted, bool unwrap)
    {
        var directory = Path.Combine(Path.GetTempPath(), "raven-propagation", Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(directory);
        try
        {
            var path = Path.Combine(directory, "PropagationContracts.dll");
            var paths = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"));
            var source = """
                namespace Contracts {
                    public interface Propagatable<S,O,R> {
                        bool TryGetOutput(out O output);
                        bool TryGetResidual(out R residual);
                    }
                    public struct Attempt : Propagatable<Attempt,int,string> {
                        public bool TryGetOutput(out int output) { output = 42; return true; }
                        public bool TryGetResidual(out string residual) { residual = "failure"; return false; }
                        public static Attempt FromResidual(string residual) => default;
                    }
                }
                """;
            if (scenario == "missing-extraction") source = source.Replace("bool TryGetOutput(out O output);", "");
            if (scenario == "ref-factory") source = source.Replace("FromResidual(string", "FromResidual(ref string");
            var declarations = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("PropagationContracts",
                [Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText(source)],
                paths.Select(p => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(p)),
                new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
            using (var stream = File.Create(path))
            {
                var emitted = declarations.Emit(stream);
                Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
            }
            var contract = scenario == "default" ? null : new RuntimePropagationContract(
                scenario == "wrong-assembly" ? "Missing" : "PropagationContracts",
                scenario == "wrong-name" ? "Contracts.Missing`3" : "Contracts.Propagatable`3");
            var compilation = Compilation.Create("Consumer", [SyntaxTree.ParseText($$"""
                func Test(value: Contracts.Attempt) -> Contracts.Attempt {
                    let output: int = value{{(unwrap ? "!" : "?")}}
                    return value
                }
                """)], paths.Append(path).Select(MetadataReference.CreateFromFile).ToArray(),
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, runtimePropagationContract: contract));
            var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
            if (scenario == "ref-factory")
                Assert.Contains(errors, error => error.Id == "RAV0023");
            if (!accepted) { Assert.NotEmpty(errors); return; }
            Assert.Empty(errors);
            using var image = new MemoryStream();
            var emission = compilation.Emit(image);
            Assert.True(emission.Success, string.Join("\n", emission.Diagnostics));
            image.Position = 0;
            using var reader = new PEReader(image);
            var metadata = reader.GetMetadataReader();
            foreach (var handle in metadata.MethodDefinitions)
            {
                var method = metadata.GetMethodDefinition(handle);
                if (method.RelativeVirtualAddress != 0)
                    Assert.Empty(reader.GetMethodBody(method.RelativeVirtualAddress).ExceptionRegions);
            }

            var tree = compilation.SyntaxTrees.Single();
            var propagation = tree.GetRoot().DescendantNodes().OfType<ExpressionSyntax>().Single(node =>
                unwrap ? node is PostfixOperatorExpressionSyntax : node is PropagateExpressionSyntax);
            Assert.Equal(SpecialType.System_Int32, compilation.GetSemanticModel(tree).GetTypeInfo(propagation).Type!.SpecialType);
        }
        finally { Directory.Delete(directory, true); }
    }

    [Theory]
    [InlineData("Residual", true)]
    [InlineData("Other", false)]
    public void NativeContractResolvesPayloadsByAssociatedName(string residualName, bool accepted)
    {
        var tree = SyntaxTree.ParseText($$"""
            public interface Outcome {
                type {{residualName}}
                type Output
                func TryGetOutput(out item: Self::Output) -> bool
                func TryGetResidual(out reason: Self::{{residualName}}) -> bool
            }
            public struct Attempt : Outcome<string, int> {
                func TryGetOutput(out item: int) -> bool { item = 42; return true }
                func TryGetResidual(out reason: string) -> bool { reason = ""; return false }
                static func FromResidual(reason: string) -> Attempt => Attempt()
            }
            func Forward(input: Attempt) -> Attempt {
                let item: int = input?
                return input
            }
            """);
        var corePath = TestMetadataReferences.Default.OfType<PortableExecutableReference>()
            .Single(reference => Path.GetFileName(reference.FilePath) == "System.Runtime.dll").FilePath!;
        using var core = Mono.Cecil.AssemblyDefinition.ReadAssembly(corePath);
        core.Name.Name = "NeoCLR.CoreProbe";
        core.Name.PublicKey = [];
        using var image = new MemoryStream();
        core.Write(image);
        var references = TestMetadataReferences.Default.Append(MetadataReference.CreateFromImage(image.ToArray())).ToArray();
        var options = CompilationOptions.NeoCLR.WithOutputKind(OutputKind.DynamicallyLinkedLibrary)
            .WithRuntimeTypeOfContract(null).WithRuntimeDisposalContract(null).WithRuntimeIterationContract(null)
            .WithRuntimePropagationContract(new("NativeProtocol", "Outcome`2"));
        var compilation = Compilation.Create("NativeProtocol", [tree], references, options);
        var diagnostics = compilation.GetDiagnostics();
        var node = Assert.Single(tree.GetRoot().DescendantNodes().OfType<PropagateExpressionSyntax>());
        var type = compilation.GetSemanticModel(tree).GetTypeInfo(node).Type;
        Assert.True(accepted == (type?.SpecialType == SpecialType.System_Int32), string.Join("\n", diagnostics));
    }

    [Fact]
    public void CopiesPreserveTheContractAndResetRestoresDefault()
    {
        var contract = new RuntimePropagationContract("Target", "System.Propagatable`3");
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, runtimePropagationContract: contract)
            .WithRunAnalyzers(false).WithOutputKind(OutputKind.ConsoleApplication)
            .WithRuntimeIterationContract(null).WithMetadataImportOptions(null);
        Assert.Equal(contract, options.RuntimePropagationContract);
        Assert.Null(options.WithRuntimePropagationContract(null).RuntimePropagationContract);
    }
}
