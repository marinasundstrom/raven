using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class TopLevelGlobalStatementTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void LocalShadowsImplicitArgsOnlyAfterDeclaration(bool diagnosticsFirst, bool reverse)
    {
        const string source = """
            let count = args.Length
            let args = 42
            let result: int = args
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, assemblyName: "app");
        var model = compilation.GetSemanticModel(tree);
        var uses = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Where(id => id.Identifier.ValueText == "args").ToArray();
        Assert.Equal(2, uses.Length);

        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        foreach (var index in reverse ? new[] { 1, 0 } : new[] { 0, 1 })
        {
            var symbol = model.GetSymbolInfo(uses[index]).Symbol;
            var type = model.GetTypeInfo(uses[index]).Type;
            if (index == 0)
            {
                var parameter = Assert.IsAssignableFrom<ParameterSymbol>(symbol);
                Assert.Equal(SpecialType.System_String, Assert.IsAssignableFrom<ArrayTypeSymbol>(type).ElementType.SpecialType);
                Assert.True(SymbolEqualityComparer.Default.Equals(parameter.Type, type));
            }
            else
            {
                var local = Assert.IsAssignableFrom<LocalSymbol>(symbol);
                Assert.Equal(SpecialType.System_Int32, type?.SpecialType);
                Assert.True(SymbolEqualityComparer.Default.Equals(local.Type, type));
            }
        }

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        Assert.Single(diagnostics.Where(d => d.Id == "RAV0168"));
    }

    [Fact]
    public void GlobalStatements_CanReferenceTopLevelTypes()
    {
        const string source = """
let greeter: IGreeter = Greeter();
greeter.Greet();
let shade = Shade.Green;

interface IGreeter {
    public func Greet() -> unit;
};

class Greeter : IGreeter {
    public func Greet() -> unit => ();
};

enum Shade {
    Red,
    Green,
};
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();

        var classDeclaration = root.DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var interfaceDeclaration = root.DescendantNodes().OfType<InterfaceDeclarationSyntax>().Single();
        var enumDeclaration = root.DescendantNodes().OfType<EnumDeclarationSyntax>().Single();

        var classSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(classDeclaration));
        var interfaceSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(interfaceDeclaration));
        var enumSymbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(enumDeclaration));

        var greeterCreation = root
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(invocation => invocation.Expression is IdentifierNameSyntax id && id.Identifier.ValueText == "Greeter");
        var creationType = model.GetTypeInfo(greeterCreation);
        Assert.Same(interfaceSymbol, creationType.Type);

        var annotationType = root
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .First(id => id.Identifier.ValueText == "IGreeter");
        var annotatedInfo = model.GetTypeInfo(annotationType);
        Assert.Same(interfaceSymbol, annotatedInfo.Type);

        var enumAccess = root
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single(access => access.Expression is IdentifierNameSyntax id && id.Identifier.ValueText == "Shade");
        var enumMember = Assert.IsAssignableFrom<FieldSymbol>(model.GetSymbolInfo(enumAccess).Symbol);
        Assert.Same(enumSymbol, enumMember.ContainingType);
    }

    [Fact]
    public void EmptyTopLevelProgram_BindsWithoutErrors()
    {
        var tree = SyntaxTree.ParseText(string.Empty);
        var compilation = CreateCompilation(tree, assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);

        var programType = compilation.GetTypeByMetadataName("Program");
        Assert.NotNull(programType);

        var entryPoint = compilation.GetEntryPoint();
        Assert.Null(entryPoint);
    }

    [Fact]
    public void GetBoundNode_GlobalStatement_BindsContainedStatement()
    {
        const string source = """
let value = 1
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, assemblyName: "app");
        var model = compilation.GetSemanticModel(tree);
        var globalStatement = tree.GetRoot().Members.OfType<GlobalStatementSyntax>().Single();

        var boundNode = model.GetBoundNode(globalStatement);

        Assert.IsType<BoundLocalDeclarationStatement>(boundNode);
    }

    [Fact]
    public void GlobalStatements_CanBeDisabledByCompilationOptions()
    {
        const string source = """
let x = 1
""";

        var tree = SyntaxTree.ParseText(source);
        var options = new CompilationOptions(OutputKind.ConsoleApplication)
            .WithAllowGlobalStatements(false);
        var compilation = CreateCompilation([tree], options, assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Id == "RAV7001");
    }

    [Fact]
    public void TopLevelFunctionMain_IsEntryPoint()
    {
        const string source = """
func Main() -> int => 0
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error));

        var entryPoint = compilation.GetEntryPoint();
        var mainSymbol = Assert.IsAssignableFrom<MethodSymbol>(entryPoint);

        Assert.False(mainSymbol.IsImplicitlyDeclared);
        Assert.Equal("NamespaceMembers", mainSymbol.ContainingType?.Name);
    }

    [Fact]
    public void TopLevelFunctionMain_CanCoexistWithOtherMembers()
    {
        const string source = """
func Helper() -> unit => ();

func Main(args: string[]) -> unit {
    Helper();
}

namespace Utility
{
    class Widget { }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.Empty(diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error));

        var entryPoint = compilation.GetEntryPoint();
        var mainSymbol = Assert.IsAssignableFrom<MethodSymbol>(entryPoint);

        Assert.False(mainSymbol.IsImplicitlyDeclared);
        Assert.Equal("NamespaceMembers", mainSymbol.ContainingType?.Name);
    }

    [Fact]
    public void GlobalStatements_CanReferenceTopLevelFunctionsDeclaredLaterWithCollectionArgument()
    {
        const string source = """
let result = test([])

func test(items: int[]) -> int {
    return items.Length
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(
            [tree],
            new CompilationOptions(OutputKind.ConsoleApplication),
            assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Id == "RAV0103");
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void TopLevelFunctionMain_RejectsAdditionalGlobalStatements()
    {
        const string source = """
import System.Console.*

let x = 2

func Main() -> unit {
    WriteLine("Hello World");
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, d => d.Descriptor == CompilerDiagnostics.TopLevelStatementsDisallowedWithMainFunction);
        Assert.DoesNotContain(diagnostics, d => d.Descriptor == CompilerDiagnostics.EntryPointIsAmbiguous);
    }

    [Fact]
    public void GlobalStatements_CanBeInterleavedWithTopLevelTypeDeclarations()
    {
        const string source = """
            let widget = Widget(Name: "inline")

            record Widget(Name: string)

            let name = widget.Name
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(
            [tree],
            new CompilationOptions(OutputKind.ConsoleApplication),
            assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Descriptor == CompilerDiagnostics.FileScopedCodeOutOfOrder);
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void FileScopedNamespace_GlobalStatement_BeforeTypeDeclaration_IsAllowed()
    {
        const string source = """
namespace App;

let x = 1

class Widget { }
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Descriptor == CompilerDiagnostics.FileScopedCodeOutOfOrder);
    }

    [Fact]
    public void FileScopedNamespace_GlobalStatements_CanBeInterleavedWithTypeDeclarations()
    {
        const string source = """
            namespace App;

            let widget = Widget(Name: "inline")

            record Widget(Name: string)

            let name = widget.Name
            """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(
            [tree],
            new CompilationOptions(OutputKind.ConsoleApplication),
            assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Descriptor == CompilerDiagnostics.FileScopedCodeOutOfOrder);
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void GlobalStatements_CanReferenceMembersDeclaredInOtherFiles()
    {
        var mainTree = SyntaxTree.ParseText("""
            let vehicle = Vehicle()
            vehicle.RegistrationNumber = "RAV-1"
            vehicle.SetStatus()
            """, path: "main.rav");

        var vehicleTree = SyntaxTree.ParseText("""
            class Vehicle {
                public var RegistrationNumber: string = ""

                public func SetStatus() {
                }
            }
            """, path: "vehicle.rav");

        var compilation = CreateCompilation(
            [mainTree, vehicleTree],
            new CompilationOptions(OutputKind.ConsoleApplication),
            assemblyName: "app");

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Id == "RAV0103");
        Assert.DoesNotContain(diagnostics, d => d.Id == "RAV0117");
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
    }
}
