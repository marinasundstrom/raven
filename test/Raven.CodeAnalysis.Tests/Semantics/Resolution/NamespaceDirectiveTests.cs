using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class NamespaceDirectiveTests
{
    [Fact]
    public void NamespaceBinder_RequiresParentAndRetainsClosedTypeAndMethodGroupAliases()
    {
        const string source = """
            namespace Samples {
                alias Words = System.Collections.Generic.List<string>
                alias Print = System.Console.WriteLine

                class C {}
            }
            """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("aliases", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSetup();
        var declaration = Assert.IsAssignableFrom<BaseNamespaceDeclarationSyntax>(Assert.Single(tree.GetRoot().Members));
        var factory = compilation.BinderFactory;
        Assert.Null(factory.GetBinder(declaration));

        var imports = Assert.IsType<ImportBinder>(factory.GetBinder(declaration, compilation.GlobalBinder));
        var aliases = imports.GetAliases();
        var words = Assert.IsAssignableFrom<NamedTypeSymbol>(Assert.Single(aliases["Words"]));
        Assert.Equal(SpecialType.System_String, Assert.Single(words.TypeArguments).SpecialType);
        Assert.True(aliases["Print"].Count > 1);
        Assert.All(aliases["Print"], alias => Assert.IsAssignableFrom<MethodSymbol>(alias));
        Assert.Empty(imports.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void FileScopedNamespaceDirective_AppliesToSynthesizedProgram()
    {
        const string source = """
        namespace Samples

        System.Console.WriteLine("hi");
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "app",
            [tree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics);

        var programType = compilation.GetTypeByMetadataName("Samples.Program");
        Assert.NotNull(programType);
        Assert.Equal("Program", programType.MetadataName);

        var containingNamespace = programType!.ContainingNamespace;
        Assert.NotNull(containingNamespace);
        Assert.Equal("Samples", containingNamespace!.ToString());
    }

    [Fact]
    public void NamespaceDeclaration_BindsMembersInDeclaredNamespace()
    {
        const string source = """
        namespace Outer
        {
            namespace Inner
            {
                class C {}
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "app",
            [tree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics);

        var type = compilation.GetTypeByMetadataName("Outer.Inner.C");
        Assert.NotNull(type);
        Assert.Equal("Outer.Inner", type!.ContainingNamespace?.ToString());
    }

    [Fact]
    public void FileScopedNamespaceDirective_GlobalStatementsSeeNamespaceMembers()
    {
        const string source = """
        namespace Samples

        let person = Person()

        class Person
        {
            init () {}
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "app",
            [tree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics);
    }

    [Fact]
    public void FileScopedNamespaceDirective_GlobalStatementsUseAliasesAndNamespaceTypes()
    {
        const string source = """
        namespace Samples

        alias PrintLine = System.Console.WriteLine

        let person = Person()
        PrintLine("hi")

        open class Base {}

        class Person : Base
        {
            init () {}

            func AddRole(role: string) -> Person
            {
                self
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "app",
            [tree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics);
    }

}
