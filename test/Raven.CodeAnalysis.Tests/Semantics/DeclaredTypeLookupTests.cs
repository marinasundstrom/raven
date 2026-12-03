using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class DeclaredTypeLookupTests
{
    [Fact]
    public void LookupPreservesTreeOrderArityAndNestedDeclarationsWithoutBinding()
    {
        var first = SyntaxTree.ParseText("class Item {}\nclass Item<T> {}\nclass Outer { class Nested {} }");
        var second = SyntaxTree.ParseText("class Item {} ");
        var compilation = Compilation.Create("declarations", [first, second], []);
        var declarations = first.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().ToArray();
        Assert.True(compilation.TryGetDeclaredTypeDeclaration("Item", 0, out var item));
        Assert.Same(first, item.SyntaxTree);
        Assert.Equal(declarations[0].Span, item.Span);
        Assert.Equal(declarations[0].Kind, item.Kind);
        Assert.True(compilation.TryGetDeclaredTypeDeclaration("Item", 1, out var generic));
        Assert.Same(first, generic.SyntaxTree);
        Assert.Equal(declarations[1].Span, generic.Span);
        Assert.True(compilation.TryGetDeclaredTypeDeclaration("Nested", 0, out var nested));
        Assert.Same(first, nested.SyntaxTree);
        Assert.Equal(declarations[3].Span, nested.Span);
        Assert.False(compilation.TryGetDeclaredTypeDeclaration("item", 0, out _));
        Assert.False(compilation.TryGetDeclaredTypeDeclaration("Item", 2, out _));
        Assert.False(compilation.TryGetDeclaredTypeDeclaration("", 0, out _));
        Assert.False(compilation.TryGetDeclaredTypeSymbol("Item", 0, out _));
    }

    [Fact]
    public void MissesDoNotLeakIntoNewCompilationSnapshots()
    {
        var original = Compilation.Create("declarations", [SyntaxTree.ParseText("class Existing {}")], []);
        Assert.False(original.TryGetDeclaredTypeDeclaration("Added", 0, out _));
        var added = SyntaxTree.ParseText("class Added {}");
        var updated = original.AddSyntaxTrees(added);
        Assert.True(updated.TryGetDeclaredTypeDeclaration("Added", 0, out var declaration));
        Assert.Same(added, declaration.SyntaxTree);
        Assert.False(original.TryGetDeclaredTypeDeclaration("Added", 0, out _));
    }

    [Fact]
    public void ConcurrentColdQueriesObserveCompleteIndex()
    {
        var tree = SyntaxTree.ParseText(string.Join("\n", Enumerable.Range(0, 100).Select(i => $"class Item{i} {{}}")));
        var compilation = Compilation.Create("declarations", [tree], []);
        Parallel.For(0, 100, i =>
        {
            Assert.True(compilation.TryGetDeclaredTypeDeclaration($"Item{i}", 0, out var declaration));
            Assert.Equal($"Item{i}", Assert.IsType<ClassDeclarationSyntax>(declaration).Identifier.ValueText);
            Assert.False(compilation.TryGetDeclaredTypeDeclaration($"Missing{i}", 0, out _));
        });
    }
}
