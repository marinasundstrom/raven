using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class SourceDeclarationIndexTests
{
    private static SyntaxTree Parse(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.DoesNotContain(tree.GetDiagnostics(), item => item.Severity == DiagnosticSeverity.Error);
        return tree;
    }

    private static SourceDeclarationIndex Index(params SyntaxTree[] trees)
        => new(trees, static node => node.ChildNodes(), static _ => false);

    [Fact]
    public void NestedAndFileScopedNamespacesRetainDeclarationOrder()
    {
        var first = Parse("namespace A.B { namespace C { class Box {}\nfunc Read() {} } }");
        var second = Parse("namespace A.B.C\nclass Box {}\nfunc Read(value: int) {}\ndelegate Callback()");
        var index = Index(first, second);

        Assert.True(index.ContainsNamespace("A"));
        Assert.True(index.ContainsNamespace("A.B"));
        Assert.True(index.ContainsNamespace("A.B.C"));
        Assert.False(index.ContainsNamespace("a.b.c"));
        Assert.Empty(index.GetNamespaceDeclarations("A"));
        var trees = new[] { first, second };
        Assert.Equal(trees, index.GetNamespaceDeclarations("A.B.C").Select(node => node.SyntaxTree));
        Assert.Equal(trees, index.GetNamespaceTypes("A.B.C", "Box").Select(node => node.SyntaxTree));
        Assert.Equal(trees, index.GetNamespaceFunctions("A.B.C", "Read").Select(node => node.SyntaxTree));
        Assert.IsType<DelegateDeclarationSyntax>(Assert.Single(index.GetNamespaceTypes("A.B.C", "Callback")));
        Assert.Empty(index.GetNamespaceTypes("A.B", "Box"));
        Assert.Empty(index.GetNamespaceFunctions("A.B.C", "read"));
    }

    [Fact]
    public void EffectiveMembersAndFileLocalFilteringDriveGlobalLookups()
    {
        var source = Parse("class Existing {}\nfunc Local() {}\nfunc Exported() {}");
        var generated = Parse("class Generated {}").GetRoot().Members.Single();
        var index = new SourceDeclarationIndex([source],
            node => node.ChildNodes().Append(generated),
            global => global.Statement is FunctionStatementSyntax { Identifier.ValueText: "Local" });

        Assert.Same(generated, Assert.Single(index.GetNamespaceTypes(null, "Generated")));
        Assert.Single(index.GetNamespaceTypes("", "Existing"));
        Assert.Empty(index.GetNamespaceFunctions(null, "Local"));
        Assert.Single(index.GetNamespaceFunctions(null, "Exported"));
        Assert.Empty(index.GetNamespaceTypes(null, null));
        Assert.Empty(index.GetNamespaceFunctions(null, ""));
    }

    [Fact]
    public void ExtensionCandidatesAreUniquePerNamespaceInSourceOrder()
    {
        var first = Parse("namespace A { extension for string {}\nextension Extras for string {} }\nnamespace B { extension for int {} }");
        var second = Parse("namespace A\nclass Outer { class Inner { [Marker] func Run() {} } }");
        var third = Parse("namespace A\n[Marker] class Tagged {}");
        var index = Index(first, second, third, Parse("namespace A\nclass Plain {}"));

        Assert.Equal(new[] { first, second, third }, index.GetNamespaceExtensionDeclarationTrees("A"));
        Assert.Same(first, Assert.Single(index.GetNamespaceExtensionDeclarationTrees("B")));
        Assert.Empty(index.GetNamespaceExtensionDeclarationTrees(""));
        Assert.Single(index.GetNamespaceTypes("A", "Extras"));
        Assert.Empty(index.GetNamespaceTypes("A", "Inner"));
    }
}
