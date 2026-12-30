using Raven.CodeAnalysis.Tests;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Semantics.Tests.Metadata;

[Trait("Target", "DotNet")]
public sealed partial class AttributedCustomUnionTests : CompilationTestBase, IDisposable
{
    private readonly DirectoryInfo _directory = Directory.CreateTempSubdirectory("custom-union-");

    [Theory]
    [InlineData("struct", false)]
    [InlineData("class", false)]
    [InlineData("class", true)]
    public void TypedCaseCarrierLoadsAsUnionWithoutBoxedValue(string kind, bool includeOrdinaryConstructor)
    {
        var compilation = ImportChoice(kind, includeOrdinaryConstructor);
        var symbol = compilation.GetTypeByMetadataName("Independent.Choice");
        var union = Assert.IsAssignableFrom<UnionSymbol>(symbol);
        Assert.Equal(new[] { "First", "Second" }, union.DeclaredCaseTypes.Select(type => type.Name).Order().ToArray());
        Assert.Equal(2, union.MemberTypes.Length);
        Assert.Empty(union.GetMembers("Value"));
        Assert.False(compilation.GetTypeByMetadataName("Independent.Unrelated") is UnionSymbol);
        Assert.False(compilation.GetTypeByMetadataName("Independent.Unmarked") is UnionSymbol);
    }

    private Compilation ImportChoice(string kind, bool includeOrdinaryConstructor)
    {
        var source = $$"""
            namespace System.Runtime.CompilerServices { public sealed class UnionAttribute : System.Attribute { } }
            namespace Independent {
                [System.Runtime.CompilerServices.Union]
                public {{kind}} Choice {
                    public struct First { public First() { } }
                    public struct Second { }
                    {{(includeOrdinaryConstructor ? "public Choice() { }" : "")}}
                    public Choice(First value) { }
                    public Choice(Second value) { }
                    public bool IsFirst => false;
                    public bool IsSecond => false;
                    public First GetFirst() => default;
                    public Second GetSecond() => default;
                }
                [System.Runtime.CompilerServices.Union]
                public struct Unrelated {
                    public Unrelated(int value) { }
                    public struct Nested { }
                }
                public interface First { }
                public class Ordinary { }
                public struct Unmarked {
                    public struct Case { }
                    public Unmarked(Case value) { }
                    public bool IsCase => false;
                    public Case GetCase() => default;
                }
            }
            """;
        var version = TargetFrameworkResolver.ResolveVersion("net10.0");
        var references = TargetFrameworkResolver.GetReferenceAssemblies(version)
            .Select(path => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(path));
        var assemblyPath = Path.Combine(_directory.FullName, "Independent.dll");
        var declarations = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("Independent",
            [Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText(source)], references,
            new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
        using (var output = File.Create(assemblyPath))
        {
            var emitted = declarations.Emit(output);
            Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        }
        var (compilation, _) = CreateCompilation("", references:
            TestMetadataReferences.Default.Concat([MetadataReference.CreateFromFile(assemblyPath)]).ToArray());
        return compilation;
    }

    public void Dispose() => _directory.Delete(recursive: true);
}
