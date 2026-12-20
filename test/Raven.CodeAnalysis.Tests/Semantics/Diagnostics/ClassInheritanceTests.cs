using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class ClassInheritanceTests : CompilationTestBase
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("class Child : Parent<int>, First, Second {}", "Parent", false)]
    [InlineData("struct Child : First, Second {}", "ValueType", false)]
    [InlineData("record Child(val Id: int) : First, Second {}", "Object", true)]
    [InlineData("record struct Child(val Id: int) : First, Second {}", "ValueType", true)]
    public void NominalBaseListPreservesBaseAndInterfaces(string declaration, string expectedBase, bool isRecord)
    {
        var tree = SyntaxTree.ParseText("""
            interface First {}
            interface Second {}
            open class Parent<T> {}
            """ + "\n" + declaration);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var child = compilation.GetTypeByMetadataName("Child")!;
        Assert.Equal(expectedBase, child.BaseType?.Name);
        string[] expected = isRecord ? ["IEquatable", "First", "Second"] : ["First", "Second"];
        Assert.Equal(expected, child.Interfaces.Select(type => type.Name));
    }

    [Fact]
    public void SealedBaseClass_DerivationProducesDiagnostic()
    {
        var source = """
class Parent {};
class Derived : Parent {};
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();
        var diagnostic = Assert.Single(diagnostics);
        Assert.Equal("RAV0306", diagnostic.Descriptor.Id);
    }

    [Fact]
    public void AbstractBaseClass_DerivationWithoutOpen_Succeeds()
    {
        const string source = """
abstract class Animal {}

class Dog : Animal {}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var abstractDeclaration = (ClassDeclarationSyntax)root.Members[0];
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(abstractDeclaration));

        Assert.True(symbol.IsAbstract);
        Assert.False(symbol.IsClosed);
    }

    [Theory]
    [InlineData("class Derived : Parent {}")]
    [InlineData("class Derived : Parent { init() {} }")]
    [InlineData("class Derived() : Parent {}")]
    public void StaticBaseClass_DerivationProducesDiagnostic(string derivedDeclaration)
    {
        var source = "static class Parent {}\n" + derivedDeclaration;
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();
        var diagnostic = Assert.Single(diagnostics);
        Assert.Equal("RAV0328", diagnostic.Descriptor.Id);
    }
}
