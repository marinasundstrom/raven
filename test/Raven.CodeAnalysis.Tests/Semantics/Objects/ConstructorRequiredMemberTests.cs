using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ConstructorRequiredMemberTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("", true)]
    [InlineData("Name = \"parent\"", false)]
    public void ChildAssignmentDoesNotInitializeParent(string assignment, bool missing)
    {
        var (compilation, _) = CreateCompilation($$"""
            class Child {
                required val Name: string { init; }
            }
            class Parent {
                required val Name: string { init; }
                required val Item: Child { init; }
            }
            let parent = Parent {
                Item = Child { Name = "child" }
                {{assignment}}
            }
            """);
        Check(compilation, missing);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("Box<int>()", true)]
    [InlineData("Box<int> { Value = 1 }", false)]
    [InlineData("Derived()", true)]
    [InlineData("Derived { Value = 1 }", false)]
    public void ConstructedAndInheritedMembersRemainRequired(string call, bool missing)
    {
        var (compilation, _) = CreateCompilation($$"""
            open class Box<T> {
                required val Value: T { init; }
            }
            class Derived : Box<int> {}
            let box = {{call}}
            """);
        Check(compilation, missing);
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData("Imported()", true)]
    [InlineData("Imported { Value = 1 }", false)]
    [InlineData("Imported(1)", false)]
    public void DotNetImportedFieldHonorsConstructorContract(string call, bool missing)
    {
        var paths = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0")).ToArray();
        var library = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("RequiredLibrary",
            [Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText("""
                public class Imported {
                    public required int Value;
                    public Imported() {}
                    [System.Diagnostics.CodeAnalysis.SetsRequiredMembers]
                    public Imported(int value) => Value = value;
                }
                """)],
            paths.Select(path => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(path)),
            new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = library.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var compilation = Compilation.Create("Consumer", [SyntaxTree.ParseText($"let item = {call}")],
            [.. paths.Select(path => MetadataReference.CreateFromFile(path)), MetadataReference.CreateFromImage(image.ToArray())],
            CompilationOptions.DotNet.WithOutputKind(OutputKind.ConsoleApplication));
        Check(compilation, missing);
    }

    private static void Check(Compilation compilation, bool missing)
    {
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (missing)
            Assert.Equal(CompilerDiagnostics.RequiredMemberMustBeSet.Id, Assert.Single(errors).Id);
        else
            Assert.Empty(errors);
    }
}
