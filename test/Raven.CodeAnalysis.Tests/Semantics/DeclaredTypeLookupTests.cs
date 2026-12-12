using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class DeclaredTypeLookupTests
{
    [Fact]
    public void MemberRegistrationsKeepDistinctDeclarationsAndKinds()
    {
        var tree = SyntaxTree.ParseText("""
            class Sample {
                init(number: int) {}
                val Count: int { get; }
                event Changed: System.Action
                func Run() {}
                func Run(number: int) {}
            }
            """);
        var compilation = Compilation.Create("members", [tree], []);
        var nodes = tree.GetRoot().DescendantNodes().ToArray();
        var constructor = nodes.OfType<ConstructorDeclarationSyntax>().Single();
        var property = nodes.OfType<PropertyDeclarationSyntax>().Single();
        var changed = nodes.OfType<EventDeclarationSyntax>().Single();
        var methods = nodes.OfType<MethodDeclarationSyntax>().ToArray();
        Assert.Equal(2, methods.Length);
        var ctor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        var count = Make<PropertySymbol>(SymbolKind.Property, "Count");
        var handler = Make<EventSymbol>(SymbolKind.Event, "Changed");
        var first = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var second = Make<MethodSymbol>(SymbolKind.Method, "Run");

        compilation.RegisterMethodSymbol(constructor, ctor);
        compilation.RegisterPropertySymbol(property, count);
        compilation.RegisterEventSymbol(changed, handler);
        compilation.RegisterMethodSymbol(methods[0], first);
        compilation.RegisterMethodSymbol(methods[1], second);
        Assert.True(compilation.TryGetMethodSymbol(constructor, out var actualCtor));
        Assert.Same(ctor, actualCtor);
        Assert.True(compilation.TryGetPropertySymbol(property, out var actualCount));
        Assert.Same(count, actualCount);
        Assert.True(compilation.TryGetEventSymbol(changed, out var actualHandler));
        Assert.Same(handler, actualHandler);
        Assert.True(compilation.TryGetMethodSymbol(methods[0], out var actualFirst));
        Assert.Same(first, actualFirst);
        Assert.True(compilation.TryGetMethodSymbol(methods[1], out var actualSecond));
        Assert.Same(second, actualSecond);
    }

    [Fact]
    public void RegistrationSeparatesEqualSpansAcrossTreesAndSnapshots()
    {
        var first = SyntaxTree.ParseText("class Item {}");
        var second = SyntaxTree.ParseText("class Item {}");
        var compilation = Compilation.Create("declarations", [first, second], []);
        var left = first.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var right = second.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        Assert.Equal(left.Span, right.Span);
        var root = Make<Symbol>(SymbolKind.Namespace, "Root");
        var symbol = new SourceNamedTypeSymbol("Item", null, TypeKind.Class, root, null, null, [], []);
        compilation.RegisterClassSymbol(left, symbol);
        compilation.RegisterDeclaredTypeSymbol(left, symbol);
        Assert.Same(symbol, compilation.GetClassSymbol(left));
        Assert.False(compilation.TryGetClassSymbol(right, out var missing));
        Assert.Null(missing);
        Assert.False(compilation.TryGetDeclaredTypeSymbol(right, out _));

        compilation.RegisterDeclaredTypeSymbol(right, symbol);
        Assert.True(compilation.TryGetDeclaredTypeSymbol("Item", 0, out var found));
        Assert.Same(symbol, found);
        var updated = compilation.AddSyntaxTrees(SyntaxTree.ParseText("class Added {}"));
        Assert.False(updated.TryGetDeclaredTypeSymbol(left, out _));
        Assert.False(updated.TryGetDeclaredTypeSymbol("Item", 0, out _));
    }

    [Fact]
    public void GenericRegistrationUsesSyntaxArityBeforeTypeParametersAreReady()
    {
        var tree = SyntaxTree.ParseText("class Box<T> {}");
        var compilation = Compilation.Create("declarations", [tree], []);
        var node = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var symbol = new SourceNamedTypeSymbol("Box", null, TypeKind.Class,
            Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], []);
        compilation.RegisterDeclaredTypeSymbol(node, symbol);
        Assert.True(compilation.TryGetDeclaredTypeSymbol(node, out var registered));
        Assert.Same(symbol, registered);
        Assert.False(compilation.TryGetDeclaredTypeSymbol("Box", 0, out _));
        var parameter = new SourceTypeParameterSymbol("T", symbol, symbol, null, [], [], 0, 0, [], VarianceKind.None);
        symbol.SetTypeParameters([parameter]);
        Assert.True(compilation.TryGetDeclaredTypeSymbol("Box", 1, out var generic));
        Assert.Same(symbol, generic);
        Assert.False(compilation.TryGetDeclaredTypeSymbol("Box", 0, out _));
    }

    [Fact]
    public void DistinctContainingTypesMakeSimpleNameAmbiguousWithoutLosingExactLookup()
    {
        var tree = SyntaxTree.ParseText("class A { class Item {} }\nclass B { class Item {} }");
        var compilation = Compilation.Create("declarations", [tree], []);
        var nodes = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>()
            .Where(node => node.Identifier.ValueText == "Item").ToArray();
        Assert.Equal(2, nodes.Length);
        var root = Make<Symbol>(SymbolKind.Namespace, "Root");
        var left = Nested("A");
        var right = Nested("B");
        compilation.RegisterDeclaredTypeSymbol(nodes[0], left);
        compilation.RegisterDeclaredTypeSymbol(nodes[1], right);
        Assert.False(compilation.TryGetDeclaredTypeSymbol("Item", 0, out var ambiguous));
        Assert.Null(ambiguous);
        Assert.True(compilation.TryGetDeclaredTypeSymbol(nodes[1], out var exact));
        Assert.Same(right, exact);

        SourceNamedTypeSymbol Nested(string name)
        {
            var owner = new SourceNamedTypeSymbol(name, null, TypeKind.Class, root, null, null, [], []);
            return new SourceNamedTypeSymbol("Item", null, TypeKind.Class, owner, owner, null, [], []);
        }
    }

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
