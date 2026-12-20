using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class SealedHierarchyDiagnosticsTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("class", false)]
    [InlineData("class", true)]
    [InlineData("interface", false)]
    [InlineData("interface", true)]
    public void PermitsDistinguishesSameNamedTypesAcrossNamespaces(string kind, bool permitBoth)
    {
        var permits = permitBoth ? "Left.Item, Right.Item" : "Left.Item";
        var root = SyntaxTree.ParseText($"sealed {kind} Root permits {permits} {{}}", path: "root.rvn");
        var left = SyntaxTree.ParseText("namespace Left\nclass Item : Root {}", path: "left.rvn");
        var right = SyntaxTree.ParseText("namespace Right\nclass Item : Root {}", path: "right.rvn");
        var compilation = CreateCompilation([root, left, right], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);

        if (permitBoth)
        {
            Assert.Empty(errors);
        }
        else
        {
            var diagnostic = Assert.Single(errors);
            Assert.Equal(CompilerDiagnostics.SealedHierarchyInheritanceDeniedNotPermitted.Id, diagnostic.Id);
            Assert.Same(right, diagnostic.Location.SourceTree);
        }
    }

    [Fact]
    public void SealedHierarchy_DifferentFile_ProducesRAV0334()
    {
        var tree1 = SyntaxTree.ParseText("sealed class Expr {}", path: "file1.rvn");
        var tree2 = SyntaxTree.ParseText("class Derived : Expr {}", path: "file2.rvn");
        var compilation = CreateCompilation([tree1, tree2], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == CompilerDiagnostics.SealedHierarchyInheritanceDeniedSameFile.Id);
    }

    [Fact]
    public void SealedHierarchy_Permits_RejectsUnlistedType()
    {
        var source = """
sealed class Expr permits Lit {}
class Lit : Expr {}
class NotListed : Expr {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == CompilerDiagnostics.SealedHierarchyInheritanceDeniedNotPermitted.Id);
    }

    [Fact]
    public void Permits_DuplicateType_ProducesRAV0337()
    {
        var source = """
sealed class Expr permits Lit, Lit {}
class Lit : Expr {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0337");
    }

    [Fact]
    public void Permits_UnknownType_ProducesDiagnostic()
    {
        var source = """
sealed class Expr permits DoesNotExist {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id);
    }

    [Fact]
    public void Permits_WithoutSealed_ProducesRAV0339()
    {
        var source = """
open class Expr permits Lit {}
class Lit : Expr {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0339");
    }

    [Fact]
    public void Permits_TypeNotDirectSubtype_ProducesRAV0338()
    {
        var source = """
sealed class Expr permits Other {}
class Other {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0338");
    }

    [Fact]
    public void SealedRecordHierarchy_DifferentFile_ProducesRAV0334()
    {
        var tree1 = SyntaxTree.ParseText("sealed record class Expr {}", path: "file1.rvn");
        var tree2 = SyntaxTree.ParseText("record class Derived : Expr {}", path: "file2.rvn");
        var compilation = CreateCompilation([tree1, tree2], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == CompilerDiagnostics.SealedHierarchyInheritanceDeniedSameFile.Id);
    }

    [Fact]
    public void SealedRecordHierarchy_Permits_RejectsUnlistedType()
    {
        var source = """
sealed record class Expr permits Lit {}
record class Lit : Expr {}
record class NotListed : Expr {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == CompilerDiagnostics.SealedHierarchyInheritanceDeniedNotPermitted.Id);
    }

    [Fact]
    public void SealedRecordHierarchy_Permits_TypeNotDirectSubtype_ProducesRAV0338()
    {
        var source = """
sealed record class Expr permits Other {}
record class Other {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0338");
    }

    [Fact]
    public void SealedInterface_Permits_RejectsUnlistedImplementor()
    {
        var source = """
sealed interface HttpResponse permits Success {}
class Success : HttpResponse {}
class NotListed : HttpResponse {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == CompilerDiagnostics.SealedHierarchyInheritanceDeniedNotPermitted.Id);
    }

    [Fact]
    public void SealedInterface_DifferentFile_ProducesRAV0334()
    {
        var tree1 = SyntaxTree.ParseText("sealed interface HttpResponse {}", path: "file1.rvn");
        var tree2 = SyntaxTree.ParseText("class Success : HttpResponse {}", path: "file2.rvn");
        var compilation = CreateCompilation([tree1, tree2], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == CompilerDiagnostics.SealedHierarchyInheritanceDeniedSameFile.Id);
    }

    [Fact]
    public void SealedInterface_Permits_TypeNotDirectSubtype_ProducesRAV0338()
    {
        var source = """
sealed interface HttpResponse permits Other {}
class Other {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0338");
    }

    [Fact]
    public void InterfacePermits_WithoutSealed_ProducesRAV0339()
    {
        var source = """
interface HttpResponse permits Success {}
class Success : HttpResponse {}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0339");
    }

    [Fact]
    public void SealedInterface_NestedCase_CannotCaptureOuterTypeParameter()
    {
        var source = """
sealed interface Expr<T> {
    record Box(Value: T) : Expr<T> {}
}
""";
        var tree = SyntaxTree.ParseText(source, path: "file.rvn");
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id);
    }
}
