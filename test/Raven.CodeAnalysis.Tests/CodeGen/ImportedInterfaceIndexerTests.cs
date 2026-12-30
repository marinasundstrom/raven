using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class ImportedInterfaceIndexerTests
{
    [Theory]
    [InlineData("DerivedWrite", false)]
    [InlineData("ReadAgain", true)]
    public void InheritedIndexersRespectMostDerivedAccessors(string receiver, bool readOnly)
    {
        WithContracts(references =>
        {
            var tree = SyntaxTree.ParseText($$"""
                import Contracts.*
                func Read(values: {{receiver}}<int>) -> int { return values[0] }
                func Write(values: {{receiver}}<int>) { values[0] = 42 }
                """);
            var compilation = Compilation.Create("IndexerConsumer", [tree], references,
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
            var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
            if (readOnly) Assert.Single(errors);
            else
            {
                Assert.Empty(errors);
                using var stream = new MemoryStream();
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join("\n", result.Diagnostics));
            }
        });
    }

    [Theory]
    [InlineData("DerivedWrite", false)]
    [InlineData("ReadAgain", true)]
    public void ConstrainedIndexersRespectInheritedAccessorVisibility(string receiver, bool readOnly)
    {
        WithContracts(references =>
        {
            var tree = SyntaxTree.ParseText($$"""
                import Contracts.*
                func Read<T>(items: T) -> int where T: {{receiver}}<int> => items[0]
                func Write<T>(items: T) where T: {{receiver}}<int> {
                    items[0] = 42
                }
                """);
            var compilation = Compilation.Create("ConstrainedIndexers", [tree], references,
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
            var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
            if (readOnly)
                Assert.Equal("RAV0131", Assert.Single(errors).Id);
            else
                Assert.Empty(errors);
        });
    }

    [Theory]
    [InlineData("let result = values[0]")]
    [InlineData("values[0] = 1")]
    [InlineData("values[0] += 1")]
    public void UnrelatedInheritedIndexersReportOnlyAmbiguity(string statement)
    {
        WithContracts(references =>
        {
            var compilation = Compilation.Create("AmbiguousIndexer", [SyntaxTree.ParseText($$"""
                import Contracts.*
                func Test(values: AmbiguousRead<int>) { {{statement}} }
                """)], references, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
            var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
            Assert.Equal("RAV0121", Assert.Single(errors).Id);
        });
    }

    [Theory]
    [InlineData("AmbiguousRead<int>")]
    [InlineData("Read<int> & AlternativeRead<int>")]
    public void ConstrainedReadRejectsUnrelatedInheritedIndexers(string constraint)
    {
        WithContracts(references =>
        {
            var tree = SyntaxTree.ParseText($$"""
                import Contracts.*
                func Read<T>(items: T) -> int where T: {{constraint}} => items[0]
                """);
            var compilation = Compilation.Create("AmbiguousConstrainedIndexer", [tree], references,
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
            var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
            var error = Assert.Single(errors);
            Assert.Equal("RAV0121", error.Id);
            Assert.Contains("'Read<int>.self[int]'", error.GetMessage());
            Assert.Contains("'AlternativeRead<int>.self[int]'", error.GetMessage());
        });
    }

    private static void WithContracts(Action<MetadataReference[]> action)
    {
        var directory = Path.Combine(Path.GetTempPath(), "raven-indexer-review", Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(directory);
        try
        {
            var path = Path.Combine(directory, "IndexerContracts.dll");
            var paths = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"));
            const string source = """
                namespace Contracts {
                    public interface Read<T> { T this[int index] { get; } }
                    public interface Write<T> : Read<T> { new T this[int index] { get; set; } }
                    public interface DerivedWrite<T> : Write<T> { }
                    public interface AlternativeRead<T> { T this[int index] { get; } }
                    public interface AmbiguousRead<T> : Read<T>, AlternativeRead<T> { }
                    public interface ReadAgain<T> : Write<T> { new T this[int index] { get; } }
                }
                """;
            var declarations = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("IndexerContracts",
                [Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText(source)],
                paths.Select(p => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(p)),
                new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
            using (var stream = File.Create(path))
            {
                var result = declarations.Emit(stream);
                Assert.True(result.Success, string.Join("\n", result.Diagnostics));
            }
            action(paths.Append(path).Select(MetadataReference.CreateFromFile).ToArray());
        }
        finally { Directory.Delete(directory, true); }
    }
}
