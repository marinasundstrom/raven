using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class PartialMethodTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void PartialMethodParametersBelongToMergedSignature(bool generic, bool implementationFirst)
    {
        var definition = SyntaxTree.ParseText(generic
            ? "partial class C { partial func Echo<U>(item: U) -> U; }"
            : "partial class C { partial func Echo(item: int) -> int; }");
        var implementation = SyntaxTree.ParseText(generic
            ? "partial class C { partial func Echo<T>(item: T) -> T { let result: T = item; return result } }"
            : "partial class C { partial func Echo(item: int) -> int { return item } }");
        SyntaxTree[] trees = implementationFirst ? [implementation, definition] : [definition, implementation];
        var compilation = Compilation.Create("PartialOwnership", trees, Raven.CodeAnalysis.Tests.TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        MethodSymbol? merged = null;
        foreach (var tree in trees)
        {
            var model = compilation.GetSemanticModel(tree);
            var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
            var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(syntax));
            merged ??= method;
            Assert.Same(merged, method);
            var parameter = Assert.Single(method.Parameters);
            Assert.Same(method, parameter.ContainingSymbol);
            Assert.Same(parameter, model.GetDeclaredSymbol(syntax.ParameterList.Parameters.Single()));
            if (generic)
            {
                var type = Assert.Single(method.TypeParameters);
                Assert.Same(method, type.ContainingSymbol);
                Assert.Same(type, parameter.Type);
                Assert.Same(type, method.ReturnType);
            }
        }
    }

    [Fact]
    public void PartialMethodDefinitionAndImplementation_MergeIntoSingleSymbol()
    {
        const string source = """
partial class C {
    partial func M(value: int) -> int;
}

partial class C {
    partial func M(value: int) -> int {
        return value;
    }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        compilation.EnsureSetup();
        Assert.Empty(compilation.GetDiagnostics());

        var methods = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        Assert.Equal(2, methods.Length);

        var model = compilation.GetSemanticModel(tree);
        var first = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(methods[0]));
        var second = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(methods[1]));
        var containingType = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol((TypeDeclarationSyntax)methods[0].Parent!));

        Assert.Same(first, second);
        Assert.Single(containingType.GetMembers("M").OfType<MethodSymbol>());
    }

    [Fact]
    public void PartialMethodWithoutImplementation_ReportsDiagnostic()
    {
        const string source = """
partial class C {
    partial func M() -> unit;
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0604");
    }

    [Fact]
    public void PartialMethodWithoutDefinition_ReportsDiagnostic()
    {
        const string source = """
partial class C {
    partial func M() -> unit { }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0605");
    }

    [Fact]
    public void PartialMethodInNonPartialType_ReportsDiagnostic()
    {
        const string source = """
class C {
    partial func M() -> unit;
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0606");
    }

    [Theory]
    [InlineData("scoped ", "")]
    [InlineData("", "scoped ")]
    public void PartialMethodParameters_MustHaveMatchingScopedContracts(
        string definitionModifier,
        string implementationModifier)
    {
        var source = $$"""
partial class C {
    partial func M({{definitionModifier}}value: System.Span<int>) -> unit;
    partial func M({{implementationModifier}}value: System.Span<int>) -> unit { }
}
""";

        var (compilation, _) = CreateCompilation(source);

        Assert.Contains(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0359");
    }

    [Fact]
    public void PartialMethodParameters_WithMatchingScopedContracts_AreMerged()
    {
        const string source = """
partial class C {
    partial func M(scoped value: System.Span<int>) -> unit;
    partial func M(scoped value: System.Span<int>) -> unit { }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var declarations = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        var model = compilation.GetSemanticModel(tree);

        Assert.DoesNotContain(
            compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor.Id == "RAV0359");
        Assert.Same(
            model.GetDeclaredSymbol(declarations[0]),
            model.GetDeclaredSymbol(declarations[1]));
    }
}
