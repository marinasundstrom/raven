using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Declarations = Raven.CodeAnalysis.BlockDeclarationState;
using Progress = Raven.CodeAnalysis.StatementDeclarationProgress;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class BlockDeclarationStateTests
{
    [Fact]
    public void FullDeclaratorAndIdentifierReferencesShareOneDeclarationSlot()
    {
        var node = Parse().Single();
        var state = new Declarations();
        var original = new SourceLocalSymbol("item", Named("Core", "Item"), false,
            Make<MethodSymbol>(SymbolKind.Method, "Read"), null, null,
            [node.Identifier.GetLocation()], [node.GetReference()]);
        state.AddDeclaredLocal(original, node);
        Assert.True(state.TryGetDeclaredLocal(node, out var current));
        Assert.Same(original, current);
        Assert.Same(node, original.DeclaringSyntaxReferences.Single().GetSyntax());

        var replacement = Local(node);
        state.AddDeclaredLocal(replacement, node);
        Assert.Same(replacement, Assert.Single(state.DeclaredLocals));
        Assert.Equal(1, state.Version);
        Assert.True(state.TryGetScope(original, out var scope));
        Assert.Same(node.SyntaxTree, scope.Reference.SyntaxTree);
        Assert.True(state.TryGetDeclaredLocal(node, out current));
        Assert.Same(replacement, current);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ReplacingOneTreeKeepsLocalsAtIdenticalPathsAndSpans(bool explicitUpgrade)
    {
        var state = new Declarations();
        var first = Parse().Single();
        var second = Parse().Single();
        var type = Named("Core", "Item");
        var kept = Local(first, type);
        var original = Local(second, type);
        var replacement = Local(second, type);
        state.AddDeclaredLocal(kept, first);
        state.AddDeclaredLocal(original, second);
        if (explicitUpgrade)
            state.ReplaceDeclaredLocal(original, replacement, second);
        else
            state.AddDeclaredLocal(replacement, second);

        Assert.Collection(state.DeclaredLocals,
            item => Assert.Same(kept, item),
            item => Assert.Same(replacement, item));
        Assert.Equal(explicitUpgrade ? 3 : 2, state.Version);
        Assert.True(state.TryGetDeclaredLocalInSameScope("item", first, out var other));
        Assert.Same(kept, other);
        Assert.True(state.TryGetDeclaredLocal(second, out var current));
        Assert.Same(replacement, current);
        Assert.True(state.TryGetScope(original, out var scope));
        Assert.Same(second.SyntaxTree, scope.Reference.SyntaxTree);
    }

    [Fact]
    public void RepeatedDeclarationsReuseIdentifierAndLexicalScope()
    {
        var state = new Declarations();
        var nodes = Parse("let item = 1\nfunc Nested() { let item = 2 }");
        var outer = Local(nodes[0]);
        var inner = Local(nodes[1]);
        state.AddDeclaredLocal(outer, nodes[0]);
        state.AddDeclaredLocal(inner, nodes[1]);
        state.AddDeclaredLocal(inner, nodes[1]);

        Assert.Equal(2, state.Version);
        Assert.Equal(2, state.DeclaredLocals.Length);
        Assert.Same(inner, state.GetLocal("item"));
        Assert.Null(state.GetLocal("Item"));
        Assert.True(state.TryGetScope(outer, out var outside));
        Assert.Equal(SyntaxKind.CompilationUnit, outside.Kind);
        Assert.True(state.TryGetScope(inner, out var inside));
        Assert.Equal(SyntaxKind.BlockStatement, inside.Kind);
        Assert.True(state.TryGetDeclaredLocalInSameScope("item", nodes[0], out var local));
        Assert.Same(outer, local);
        Assert.True(state.TryGetDeclaredLocal(nodes[1], out var current));
        Assert.Same(inner, current);
        Assert.False(state.TryGetDeclaredLocalInSameScope("item", Parse().Single(), out var missing));
        Assert.Null(missing);
    }

    [Fact]
    public void RebindingPromotesNameWithoutReadingUnrelatedDeclarationReferences()
    {
        var state = new Declarations();
        var nodes = Parse("let item = 1\nfunc Nested() { let item = 2 }");
        var inner = Local(nodes[1]);
        ((IdentityProxy)inner).ReadOnce.Add("get_DeclaringSyntaxReferences");
        state.AddDeclaredLocal(Local(nodes[0]), nodes[0]);
        state.AddDeclaredLocal(inner, nodes[1]);
        var updated = Local(nodes[0]);
        state.AddDeclaredLocal(updated, nodes[0]);

        Assert.Same(updated, state.GetLocal("item"));
        Assert.True(state.TryGetDeclaredLocalInSameScope("item", nodes[1], out var nested));
        Assert.Same(inner, nested);
        Assert.Equal(2, state.Version);
    }

    [Fact]
    public void LocalWithoutSyntaxReferenceCanBeUpgradedByIdentity()
    {
        var state = new Declarations();
        var node = Parse().Single();
        var original = Local(node);
        Set(original, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        state.AddDeclaredLocal(original, node);
        Assert.True(state.TryGetScope(original, out var scope));
        Assert.Equal(SyntaxKind.CompilationUnit, scope.Kind);
        Assert.False(state.TryGetDeclaredLocal(node, out var missing));
        Assert.Null(missing);
        var replacement = Local(node);
        state.ReplaceDeclaredLocal(original, replacement, node);
        Assert.Same(replacement, Assert.Single(state.DeclaredLocals));
        Assert.True(state.TryGetDeclaredLocal(node, out var resolved));
        Assert.Same(replacement, resolved);
        Assert.False(state.TryGetScope(original, out _));
    }

    [Fact]
    public void UpgradesUpdateNameAndSyntaxWithoutChangingDeclarationPosition()
    {
        var state = new Declarations();
        var nodes = Parse("let item = 1\nlet next = 2");
        var item = Local(nodes[0]);
        var next = Local(nodes[1]);
        state.AddDeclaredLocal(item, nodes[0]);
        state.AddDeclaredLocal(next, nodes[1]);
        var snapshot = state.DeclaredLocals;
        var updated = Local(nodes[0], name: "updated");
        state.ReplaceDeclaredLocal(item, updated, nodes[0]);

        Assert.Same(item, snapshot[0]);
        Assert.Same(updated, state.DeclaredLocals[0]);
        Assert.Same(next, state.DeclaredLocals[1]);
        Assert.Null(state.GetLocal("item"));
        Assert.Same(updated, state.GetLocal("updated"));
        Assert.True(state.TryGetDeclaredLocal(nodes[0], out var found));
        Assert.Same(updated, found);
        Assert.Equal(3, state.Version);
    }

    [Fact]
    public void ProgressIsMonotonicPerParentAndRestoresIndependentSnapshots()
    {
        var progress = new Progress();
        var root = Parse().Single().SyntaxTree!.GetRoot();
        var other = Parse().Single().SyntaxTree!.GetRoot();
        Assert.Equal(-1, progress.GetSeededThrough(root));
        progress.MarkSeededThrough(root, 12);
        progress.MarkSeededThrough(root, 3);
        var snapshot = progress.CreateSnapshot();
        progress.MarkSeededThrough(other, 25);
        progress.MarkSeededThrough(root, 31);
        Assert.Equal(2, progress.Count);
        Assert.Equal(31, progress.GetSeededThrough(root));
        progress.Restore(snapshot);
        Assert.Equal(1, progress.Count);
        Assert.Equal(12, progress.GetSeededThrough(root));
        Assert.Equal(-1, progress.GetSeededThrough(other));
        progress.MarkSeededThrough(root, 40);
        progress.Restore(snapshot);
        Assert.Equal(12, progress.GetSeededThrough(root));
    }

    private static VariableDeclaratorSyntax[] Parse(string source = "let item = 1")
    {
        var tree = SyntaxTree.ParseText(source, path: "same.rvn");
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
    }

    private static LocalSymbol Local(VariableDeclaratorSyntax node, TypeSymbol? type = null, string? name = null)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, name ?? node.Identifier.ValueText);
        Set(local, "get_Type", type ?? Named("Core", "Item"));
        Set(local, "get_IsMutable", false);
        Set(local, "get_IsConst", false);
        Set(local, "get_Locations", ImmutableArray<Location>.Empty);
        Set(local, "get_DeclaringSyntaxReferences", ImmutableArray.Create(new SyntaxReference(node.SyntaxTree!, node.Identifier.Span)));
        return local;
    }
}
