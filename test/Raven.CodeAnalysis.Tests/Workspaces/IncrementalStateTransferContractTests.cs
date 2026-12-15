using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "Shared")]
public sealed class IncrementalStateTransferContractTests
{
    private const string Source = "class C { func Run() { let x = 1 } }";
    private readonly SyntaxTree _tree = SyntaxTree.ParseText(Source);

    [Fact]
    public void EmptyAndUnrelatedTreesTransferNothing()
    {
        var compilation = Compilation.Create("Empty", [_tree]);
        Assert.Null(compilation.CreateIncrementalState([], [], false));
        Assert.Null(compilation.CreateIncrementalState([_tree], [], false));
        compilation.StoreSemanticDiagnosticDescriptors(Method(_tree), []);
        Assert.Null(compilation.CreateIncrementalState([SyntaxTree.ParseText(Source)], [], false));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ExactTransferKeepsStructuralEntriesAndFiltersSensitiveResults(bool block)
    {
        var compilation = Compilation.Create("Exact", [_tree]);
        var method = Method(_tree);
        var owner = new Compilation.ExecutableOwnerDescriptor(method.Span, method.Kind);
        var key = new Compilation.NodeInterestSymbolKey(method.Span, method.Kind);
        var old = new Compilation.IncrementalCompilationState();
        old.NodeInterestSymbolDescriptors[_tree] = new() { [key] = default };
        compilation.InitializeIncrementalState(old);
        var live = new NodeInterestSymbolDescriptor(method.Span, method.Kind);
        compilation.StoreNodeInterestSymbolDescriptor(method, live);
        compilation.StoreExecutableOwnerDescriptor(method, owner);
        compilation.StoreSemanticDiagnosticDescriptors(method, []);
        var state = compilation.CreateIncrementalState([_tree], [], block);
        Assert.NotNull(state);
        Assert.Equal(owner, Assert.Single(state.ExecutableOwnerDescriptors[_tree]).Value);
        Assert.Equal(!block, state.NodeInterestSymbolDescriptors.ContainsKey(_tree));
        Assert.Equal(!block, state.SemanticDiagnosticsByOwner.ContainsKey(_tree));
        if (!block)
        {
            Assert.Equal(live, state.NodeInterestSymbolDescriptors[_tree][key]);
            Assert.Equal(default, old.NodeInterestSymbolDescriptors[_tree][key]);
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void OnlyTheLatestOuterDiagnosticsCanCrossANestedChange(bool publishErrors)
    {
        var compilation = Compilation.Create("Nested", [_tree]);
        var method = Method(_tree);
        var current = SyntaxTree.ParseText("  " + Source);
        var updated = Method(current);
        var before = new Compilation.ExecutableOwnerDescriptor(method.Span, method.Kind);
        var after = new Compilation.ExecutableOwnerDescriptor(updated.Span, updated.Kind);
        var nested = new Compilation.ExecutableOwnerDescriptor(new TextSpan(after.Span.Start + 5, 5), SyntaxKind.FunctionExpression);
        var span = new TextSpan(6, 1);
        var change = new Compilation.OwnerRelativeTextChange(span, span, Compilation.OwnerRelativeChangeKind.BodyExpression);
        var changes = ImmutableDictionary<Compilation.ExecutableOwnerDescriptor, Compilation.OwnerRelativeTextChange>.Empty
            .Add(after, change).Add(nested, change);
        var old = new Compilation.IncrementalCompilationState();
        old.SemanticDiagnosticsByRelativeOwner[_tree] = new() { [new(before, 0, before.Span.Length, before.Kind)] = [] };
        compilation.InitializeIncrementalState(old);
        if (publishErrors)
            compilation.StoreSemanticDiagnosticDescriptors(method, [default]);

        var match = new Compilation.IncrementalMatchedSyntaxTree(current, _tree, [new(_tree, after, before)], changes, false);
        var state = compilation.CreateIncrementalState([], [match], false);
        if (publishErrors)
        {
            Assert.Null(state);
            return;
        }

        Assert.NotNull(state);
        var entry = Assert.Single(state.SemanticDiagnosticsByRelativeOwner[current]);
        Assert.Equal(after, entry.Key.Owner);
        Assert.True(entry.Value.IsEmpty);
    }

    [Fact]
    public void MatchedOwnersMoveIndependentlyAndUnmatchedEntriesAreDropped()
    {
        const string source = "class C { func A() {} func B() {} func Gone() {} }";
        var previous = SyntaxTree.ParseText(source);
        var current = SyntaxTree.ParseText("class C { func B() {} func A() {} }");
        var compilation = Compilation.Create("Moved", [previous]);
        var methods = previous.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        var updated = current.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        foreach (var method in methods)
            compilation.StoreNodeInterestSymbolDescriptor(method, new(method.Span, method.Kind));

        static Compilation.ExecutableOwnerDescriptor Owner(SyntaxNode node) => new(node.Span, node.Kind);
        var match = new Compilation.IncrementalMatchedSyntaxTree(current, previous,
            [new(previous, Owner(updated[0]), Owner(methods[1])), new(previous, Owner(updated[1]), Owner(methods[0]))],
            ImmutableDictionary<Compilation.ExecutableOwnerDescriptor, Compilation.OwnerRelativeTextChange>.Empty, false);
        var state = compilation.CreateIncrementalState([], [match], false);
        Assert.NotNull(state);
        var entries = state.NodeInterestSymbolDescriptorsByOwner[current];
        Assert.Equal(2, entries.Count);
        for (var i = 0; i < updated.Length; i++)
        {
            var owner = Owner(updated[i]);
            var expected = new NodeInterestSymbolDescriptor(methods[1 - i].Span, methods[1 - i].Kind);
            Assert.Equal(expected, entries[new(owner, 0, owner.Span.Length, owner.Kind)]);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void EarlierEntriesRespectDeclarationChangesAcrossSuccessiveSnapshots(bool declaration)
    {
        const string source = "class C { func Run() { let x = 1; let y = 2 } }";
        var previous = SyntaxTree.ParseText(source);
        var current = SyntaxTree.ParseText(source.Replace(declaration ? "y" : "2", declaration ? "z" : "3"));
        var compilation = Compilation.Create("Successive", [previous]);
        var method = Method(previous);
        var updated = Method(current);
        var before = new Compilation.ExecutableOwnerDescriptor(method.Span, method.Kind);
        var after = new Compilation.ExecutableOwnerDescriptor(updated.Span, updated.Kind);
        var node = method.DescendantNodes().OfType<VariableDeclaratorSyntax>().First();
        var key = new Compilation.OwnerRelativeDescriptorKey(before, node.Span.Start - method.Span.Start, node.Span.Length, node.Kind);
        var old = new Compilation.IncrementalCompilationState();
        old.NodeInterestSymbolDescriptorsByOwner[previous] = new() { [key] = default };
        old.VisibleValueScopeDeclarationsByOwner[previous] = new() { [key] = [] };
        compilation.InitializeIncrementalState(old);
        var live = new NodeInterestSymbolDescriptor(node.Span, node.Kind);
        compilation.StoreNodeInterestSymbolDescriptor(node, live);

        var span = new TextSpan(source.IndexOf(declaration ? 'y' : '2') - method.Span.Start, 1);
        var kind = declaration ? Compilation.OwnerRelativeChangeKind.BodyDeclaration : Compilation.OwnerRelativeChangeKind.BodyExpression;
        var changes = ImmutableDictionary<Compilation.ExecutableOwnerDescriptor, Compilation.OwnerRelativeTextChange>.Empty
            .Add(after, new(span, span, kind));
        var match = new Compilation.IncrementalMatchedSyntaxTree(current, previous, [new(previous, after, before)], changes, false);
        var state = compilation.CreateIncrementalState([], [match], false);
        Assert.NotNull(state);
        Assert.Equal(live, state.NodeInterestSymbolDescriptorsByOwner[current][key]);
        Assert.Equal(!declaration, state.VisibleValueScopeDeclarationsByOwner.ContainsKey(current));
        Assert.Equal(default, old.NodeInterestSymbolDescriptorsByOwner[previous][key]);
    }

    private static MethodDeclarationSyntax Method(SyntaxTree tree) =>
        tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
}
