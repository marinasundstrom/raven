using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class PartialTypeTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("class", TypeKind.Class, false)]
    [InlineData("struct", TypeKind.Struct, false)]
    [InlineData("record class", TypeKind.Class, true)]
    [InlineData("record struct", TypeKind.Struct, true)]
    public void NestedPartialTypeKeepsItsOwnerAndGenericIdentity(string kind, TypeKind expectedKind, bool isRecord)
    {
        var source = $"partial class Outer {{ partial {kind} Inner<T> {{ }} }}";
        var first = SyntaxTree.ParseText(source, path: "First.rvn");
        var second = SyntaxTree.ParseText(source, path: "Second.rvn");
        var compilation = CreateCompilation(new[] { first, second },
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");

        SourceNamedTypeSymbol GetInner(SyntaxTree tree)
        {
            var outer = Assert.IsType<ClassDeclarationSyntax>(Assert.Single(tree.GetRoot().Members));
            var inner = Assert.IsAssignableFrom<TypeDeclarationSyntax>(Assert.Single(outer.Members));
            return Assert.IsType<SourceNamedTypeSymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(inner));
        }

        var symbol = GetInner(second);
        Assert.Same(symbol, GetInner(first));
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(expectedKind, symbol.TypeKind);
        Assert.Equal(isRecord, symbol.IsRecord);
        Assert.Equal(Accessibility.Public, symbol.DeclaredAccessibility);
        Assert.Equal(Accessibility.Internal, symbol.ContainingType!.DeclaredAccessibility);
        Assert.Equal("T", Assert.Single(symbol.TypeParameters).Name);
        Assert.Equal(2, symbol.DeclaringSyntaxReferences.Length);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("interface", "T", false)]
    [InlineData("interface", "U", true)]
    [InlineData("union", "T", false)]
    [InlineData("union", "U", true)]
    public void PartialCompatibilityChecksGenericParameterNames(string kind, string parameter, bool mismatch)
    {
        var body = kind == "union" ? "case Some(value: T)" : "";
        var first = SyntaxTree.ParseText($"partial {kind} Box<T> {{ {body} }}", path: "First.rvn");
        var second = SyntaxTree.ParseText($"partial {kind} Box<{parameter}> {{}}", path: "Second.rvn");
        var compilation = CreateCompilation(new[] { first, second }, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            assemblyName: "lib");
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (mismatch)
        {
            var diagnostic = Assert.Single(errors);
            Assert.Equal(CompilerDiagnostics.PartialTypeDeclarationTypeParametersMustMatch, diagnostic.Descriptor);
            Assert.Same(second, diagnostic.Location.SourceTree);
            var declaration = Assert.IsAssignableFrom<BaseTypeDeclarationSyntax>(
                Assert.Single(second.GetRoot().Members));
            Assert.Equal(declaration.Identifier.Span, diagnostic.Location.SourceSpan);
        }
        else
        {
            Assert.Empty(errors);
        }
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("ref")]
    [InlineData("readonly")]
    public void PartialCompatibilityOnlyFlagsConflictingParts(string modifier)
    {
        var first = SyntaxTree.ParseText("partial struct Buffer {}", path: "First.rvn");
        var second = SyntaxTree.ParseText($"partial {modifier} struct Buffer {{}}", path: "Second.rvn");
        var third = SyntaxTree.ParseText("partial struct Buffer {}", path: "Third.rvn");
        var compilation = CreateCompilation(new[] { first, second, third }, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary),
            assemblyName: "lib");
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(modifier == "ref" ? CompilerDiagnostics.PartialTypeDeclarationRefModifierMismatch
            : CompilerDiagnostics.PartialTypeDeclarationReadonlyModifierMismatch, diagnostic.Descriptor);
        Assert.Same(second, diagnostic.Location.SourceTree);
    }

    [Fact]
    public void PartialInterfaceDeclarationsAcrossSyntaxTrees_MergeMembers()
    {
        const string sourceA = """
partial interface IValueProvider {
    func GetA() -> int;
}
""";

        const string sourceB = """
partial interface IValueProvider {
    func GetB() -> int;
}
""";

        var treeA = SyntaxTree.ParseText(sourceA);
        var treeB = SyntaxTree.ParseText(sourceB);

        var compilation = CreateCompilation(new[] { treeA, treeB }, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        compilation.EnsureSetup();
        Assert.Empty(compilation.GetDiagnostics());

        var modelA = compilation.GetSemanticModel(treeA);
        var modelB = compilation.GetSemanticModel(treeB);
        var declA = Assert.IsType<InterfaceDeclarationSyntax>(Assert.Single(treeA.GetRoot().Members));
        var declB = Assert.IsType<InterfaceDeclarationSyntax>(Assert.Single(treeB.GetRoot().Members));
        var symbolA = Assert.IsAssignableFrom<NamedTypeSymbol>(modelA.GetDeclaredSymbol(declA));
        var symbolB = Assert.IsAssignableFrom<NamedTypeSymbol>(modelB.GetDeclaredSymbol(declB));

        Assert.Same(symbolA, symbolB);
        Assert.Single(symbolA.GetMembers("GetA"));
        Assert.Single(symbolA.GetMembers("GetB"));
    }

    [Fact]
    public void PartialTypeDeclarations_WithDifferentAccessibility_ReportDiagnostic()
    {
        const string source = """
public partial class C { }
internal partial class C { }
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0602");
    }

    [Fact]
    public void PartialTypeDeclarations_WithDifferentTypeParameters_ReportDiagnostic()
    {
        const string source = """
partial class Box<T> { }
partial class Box<U> { }
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0603");
    }

    [Fact]
    public void FileScopedType_IsAccessibleOnlyWithinDeclaringFile()
    {
        var treeA = SyntaxTree.ParseText("""
fileprivate class Helper { }

class SameFileUser {
    func Use(value: Helper) { }
}
""", path: "a.rav");

        var treeB = SyntaxTree.ParseText("""
class OtherFileUser {
    func Use(value: Helper) { }
}
""", path: "b.rav");

        var compilation = CreateCompilation(new[] { treeA, treeB }, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();

        Assert.DoesNotContain(diagnostics, d => d.Location.SourceTree == treeA && d.Severity == DiagnosticSeverity.Error);
        Assert.Contains(diagnostics, d => d.Location.SourceTree == treeB && d.Descriptor == CompilerDiagnostics.SymbolIsInaccessible);
    }

    [Fact]
    public void FileScopedType_UsesMangledMetadataName()
    {
        var tree = SyntaxTree.ParseText("""
fileprivate class Helper { }
""", path: "file.rav");

        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        compilation.EnsureSetup();

        var model = compilation.GetSemanticModel(tree);
        var declaration = Assert.IsType<ClassDeclarationSyntax>(Assert.Single(tree.GetRoot().Members));
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));

        Assert.Equal("Helper", symbol.Name);
        Assert.StartsWith("__fs$", symbol.MetadataName);
        Assert.NotEqual("Helper", symbol.MetadataName);
    }

    [Fact]
    public void FileScopedType_DoesNotBreakFunctionTypeSignaturesInGenericMembers()
    {
        var tree = SyntaxTree.ParseText("""
fileprivate class Helpers<T> {
    func Tap(action: T -> ()) -> () {
    }
}
""", path: "file.rav");

        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();

        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void FileScopedPartialType_AcrossFiles_ReportsDiagnostic()
    {
        var treeA = SyntaxTree.ParseText("fileprivate partial class Helper { }", path: "a.rav");
        var treeB = SyntaxTree.ParseText("fileprivate partial class Helper { }", path: "b.rav");

        var compilation = CreateCompilation(new[] { treeA, treeB }, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();

        Assert.Contains(diagnostics, d => d.Descriptor.Id == "RAV0619");
    }
}
