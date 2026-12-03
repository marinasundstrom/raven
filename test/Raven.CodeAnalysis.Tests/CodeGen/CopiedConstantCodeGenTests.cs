using System.Reflection;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class CopiedConstantCodeGenTests
{
    [Theory]
    [InlineData(false, false, false)]
    [InlineData(false, false, true)]
    [InlineData(false, true, false)]
    [InlineData(false, true, true)]
    [InlineData(true, false, false)]
    [InlineData(true, false, true)]
    [InlineData(true, true, false)]
    [InlineData(true, true, true)]
    public void CopiedSourceConstantRemainsLiteralAcrossDeclarationAndAnalyzerOrdering(bool reverse, bool analyze, bool inferred)
    {
        // These source declarations shadow bootstrap metadata, as they do during the compiler port.
        string[] sources =
        [
            """
            namespace Raven.CodeAnalysis.Targets
            import System.*

            internal static partial class NeoClrCliCompatibility {
                private const CoreAssemblyName: string = NeoClrCliProfile.CoreAssemblyName

                internal static func UsesLegacyContract(options: CompilationOptions) -> bool =>
                    options.TargetCoreAssemblyName == CoreAssemblyName
            }
            """,
            """
            namespace Raven.CodeAnalysis.Targets

            internal static class NeoClrCliProfile {
                internal const CoreAssemblyName: string = "NeoCLR.CoreProbe"
            }
            """
        ];
        if (inferred)
            sources[0] = sources[0].Replace("CoreAssemblyName: string =", "CoreAssemblyName =");
        if (reverse)
            Array.Reverse(sources);

        var trees = sources.Select((source, index) => SyntaxTree.ParseText(source, path: $"{index}.rvn")).ToArray();
        var references = TestMetadataReferences.Default.Append(MetadataReference.CreateFromFile(typeof(Compilation).Assembly.Location)).ToArray();
        var compilation = Compilation.Create("Raven.CodeAnalysis.Tests", trees, references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithFrameworkProjectionMode(FrameworkProjectionMode.None));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        if (analyze)
        {
            var workspace = new AdhocWorkspace();
            var project = workspace.CurrentSolution.AddProject("ConstantProbe").Projects.Single()
                .WithCompilationOptions(compilation.Options).AddBuiltInAnalyzers(false);
            foreach (var analyzer in project.AnalyzerReferences.SelectMany(reference => reference.GetAnalyzers()))
                Assert.True(analyzer.AnalyzeWithResult(compilation, null, CancellationToken.None).Succeeded);
        }

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        var type = assembly.GetType("Raven.CodeAnalysis.Targets.NeoClrCliCompatibility")!;
        var field = type.GetField("CoreAssemblyName", BindingFlags.NonPublic | BindingFlags.Static)!;
        Assert.True(field.IsLiteral);
        Assert.Equal("NeoCLR.CoreProbe", field.GetRawConstantValue());
        var method = type.GetMethod("UsesLegacyContract", BindingFlags.NonPublic | BindingFlags.Static)!;
        Assert.Equal(false, method.Invoke(null, [CompilationOptions.DotNet]));
        Assert.Equal(true, method.Invoke(null, [CompilationOptions.DotNet.WithTargetCoreAssemblyName("NeoCLR.CoreProbe")]));
    }
}
