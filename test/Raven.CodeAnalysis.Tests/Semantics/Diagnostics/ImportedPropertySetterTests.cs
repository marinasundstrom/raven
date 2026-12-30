using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Semantics.Diagnostics;

[Trait("Target", "DotNet")]
public class ImportedPropertySetterTests
{
    [Theory]
    [InlineData("value.WriteOnly = 1", null)]
    [InlineData("value.WriteOnly += 1", "RAV0154")]
    [InlineData("value.WriteOnly++", "RAV0154")]
    [InlineData("--value.WriteOnly", "RAV0154")]
    [InlineData("value.HiddenRead = 1", null)]
    [InlineData("value.HiddenRead += 1", "RAV0500")]
    [InlineData("value.HiddenRead--", "RAV0500")]
    [InlineData("++value.HiddenRead", "RAV0500")]
    [InlineData("value[0]++", "RAV0200")]
    [InlineData("--value[0]", "RAV0200")]
    [InlineData("value[\"key\"]++", null)]
    public void DotNet_UpdateRequiresBothAccessors(string statement, string? expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            import Raven.CodeAnalysis.Tests.Semantics.Diagnostics.*
            func Update(value: ImportedPropertyFixture) {
                {{statement}}
            }
            """);
        var compilation = Compilation.Create("UpdateConsumer", [tree], s_references.Value,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (expected is null)
            Assert.Empty(errors);
        else
            Assert.Equal(expected, Assert.Single(errors).Id);
    }

    [Theory]
    [InlineData("=", false)]
    [InlineData("+=", true)]
    public void DotNetWriteOnlyInitializerRequiresGetterOnlyForCompoundAssignment(string op, bool requiresGetter)
    {
        var tree = SyntaxTree.ParseText($$"""
            import Raven.CodeAnalysis.Tests.Semantics.Diagnostics.*
            let item = ImportedPropertyFixture { WriteOnly {{op}} 1 }
            """);
        var compilation = Compilation.Create("InitializerConsumer", [tree],
            s_references.Value,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.ConsoleApplication));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (requiresGetter)
            Assert.Equal("RAV0154", Assert.Single(errors).Id);
        else
            Assert.Empty(errors);
    }

    [Theory]
    [InlineData("value[0] = 1", true)]
    [InlineData("value[0] += 1", true)]
    [InlineData("value[\"key\"] = 1", false)]
    [InlineData("value.Restricted = 1", true)]
    [InlineData("value.Restricted += 1", true)]
    [InlineData("value.Restricted++", true)]
    [InlineData("++value.Restricted", true)]
    [InlineData("1 |> value.Restricted", true)]
    [InlineData("1 |> value.Writable", false)]
    [InlineData("value.Writable = 1", false)]
    [InlineData("value.Writable += 1", false)]
    [InlineData("value.Writable++", false)]
    public void ImportedSetterAccessibilityIsChecked(string statement, bool rejects)
    {
        var tree = SyntaxTree.ParseText("""
            import Raven.CodeAnalysis.Tests.Semantics.Diagnostics.*
            func Update(value: ImportedPropertyFixture) -> int {
            """ + "\n" + statement + "\nreturn value.Restricted\n}");
        var compilation = Compilation.Create("SetterConsumer", [tree],
            s_references.Value,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        if (rejects && statement.Contains('['))
            Assert.NotEmpty(errors);
        else if (rejects)
            Assert.Contains(errors, d => d.Descriptor == CompilerDiagnostics.PropertyOrIndexerCannotBeAssignedIsReadOnly);
        else
            Assert.Empty(errors);
    }

    // Import only the fixture. The test assembly also depends on the compiler and test runner.
    private static readonly Lazy<MetadataReference[]> s_references = new(() =>
    {
        var library = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("PropertyLibrary",
            [Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText("""
                namespace Raven.CodeAnalysis.Tests.Semantics.Diagnostics;
                public class ImportedPropertyFixture
                {
                    public int this[int index] { get => 0; private set { } }
                    public int this[string index] { get => 0; set { } }
                    public int Restricted { get; private set; }
                    public int HiddenRead { private get; set; }
                    public int WriteOnly { set { } }
                    public int Writable { get; set; }
                }
                """)],
            TestMetadataReferences.Default.OfType<PortableExecutableReference>()
                .Select(reference => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(reference.FilePath!)),
            new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = library.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        return [.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(image.ToArray())];
    });
}
