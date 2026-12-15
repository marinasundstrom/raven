using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "Shared")]
public sealed class IncrementalStateContractTests
{
    private readonly SyntaxTree _tree = SyntaxTree.ParseText("class C { func Run() { let x = 1 } }");

    [Fact]
    public void DetachedOwnersDoNotReadOrPublishTreeState()
    {
        var compilation = Compilation.Create("Detached", [_tree]);
        var detached = Method(_tree).Green.CreateRed();
        Assert.Null(detached.SyntaxTree);
        Assert.False(compilation.IsChangedExecutableOwner(detached));
        Assert.False(compilation.TryGetExecutableOwnerChange(detached, out _));
        Assert.False(compilation.TryGetMatchedExecutableOwner(detached, out _));
        compilation.StoreSemanticDiagnosticDescriptors(detached, []);
        Assert.False(compilation.TryGetSemanticDiagnosticDescriptors(detached, out _));
        compilation.StoreBinderParentAnchorDescriptor(detached, default);
        Assert.False(compilation.TryGetBinderParentAnchorDescriptor(detached, out _));
    }

    [Fact]
    public void LiveDescriptorsAreIndependentAndScopedToOneTree()
    {
        var other = SyntaxTree.ParseText("class C { func Run() { let x = 1 } }");
        var compilation = Compilation.Create("Live", [_tree, other]);
        var method = Method(_tree);
        var node = method.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var symbol = new NodeInterestSymbolDescriptor(node.Span, node.Kind);
        var root = new Compilation.InterestBindingRootDescriptor(method.Span, method.Kind);
        var context = new Compilation.ContextualBindingRootDescriptor(node.Span, node.Kind);
        var anchor = new Compilation.BinderParentAnchorDescriptor(method.Span, method.Kind);
        var owner = new Compilation.ExecutableOwnerDescriptor(method.Span, method.Kind);
        ImmutableArray<Compilation.VisibleValueDeclarationDescriptor> declarations =
            [new("x", node.Span.Start, new(node.Span, node.Kind))];

        compilation.StoreNodeInterestSymbolDescriptor(node, symbol);
        compilation.StoreInterestBindingRootDescriptor(node, root);
        compilation.StoreContextualBindingRootDescriptor(node, context);
        compilation.StoreBinderParentAnchorDescriptor(node, anchor);
        compilation.StoreExecutableOwnerDescriptor(node, owner);
        compilation.StoreVisibleValueScopeDeclarations(node, declarations);
        compilation.StoreSemanticDiagnosticDescriptors(method, []);

        Assert.True(compilation.TryGetNodeInterestSymbolDescriptor(node, out var actualSymbol));
        Assert.Equal(symbol, actualSymbol);
        Assert.True(compilation.TryGetInterestBindingRootDescriptor(node, out var actualRoot));
        Assert.Equal(root, actualRoot);
        Assert.True(compilation.TryGetContextualBindingRootDescriptor(node, out var actualContext));
        Assert.Equal(context, actualContext);
        Assert.True(compilation.TryGetBinderParentAnchorDescriptor(node, out var actualAnchor));
        Assert.Equal(anchor, actualAnchor);
        Assert.True(compilation.TryGetExecutableOwnerDescriptor(node, out var actualOwner));
        Assert.Equal(owner, actualOwner);
        Assert.True(compilation.TryGetVisibleValueScopeDeclarations(node, out var values));
        Assert.True(declarations == values);
        Assert.True(compilation.TryGetSemanticDiagnosticDescriptors(method, out var diagnostics));
        Assert.True(diagnostics.IsEmpty);
        Assert.False(compilation.HasTransferredSemanticDiagnosticsForTesting(method));
        Assert.False(compilation.HasTransferredNodeInterestSymbolDescriptorForTesting(node));
        var unrelated = Method(other).DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        Assert.False(compilation.TryGetNodeInterestSymbolDescriptor(unrelated, out _));
        Assert.False(compilation.TryGetSemanticDiagnosticDescriptors(Method(other), out _));
    }

    [Fact]
    public void FunctionExpressionUsesItsOwnRebindingRoot()
    {
        var tree = SyntaxTree.ParseText("let transform = func(value: int) => value");
        var compilation = Compilation.Create("Function", [tree]);
        var function = tree.GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var descriptor = new Compilation.FunctionExpressionRebindRootDescriptor(function.Span, function.Kind);
        compilation.StoreFunctionExpressionRebindRootDescriptor(function, descriptor);
        Assert.True(compilation.TryGetFunctionExpressionRebindRootDescriptor(function, out var actual));
        Assert.Equal(descriptor, actual);
        Assert.False(compilation.HasTransferredFunctionExpressionRebindRootDescriptorForTesting(function));
    }

    [Fact]
    public void LiveResultsOverrideExactTransfersWhichOverrideMatchedOwners()
    {
        var previous = SyntaxTree.ParseText("class C { func Run() { let x = 1 } }");
        var compilation = Compilation.Create("Reuse", [_tree]);
        var method = Method(_tree);
        var node = method.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var owner = new Compilation.ExecutableOwnerDescriptor(method.Span, method.Kind);
        var key = new Compilation.NodeInterestSymbolKey(node.Span, node.Kind);
        var relative = new Compilation.OwnerRelativeDescriptorKey(owner, node.Span.Start - owner.Span.Start, node.Span.Length, node.Kind);
        var previousValue = new NodeInterestSymbolDescriptor(method.Span, method.Kind);
        var exact = new NodeInterestSymbolDescriptor(node.Span, node.Kind);
        var live = new NodeInterestSymbolDescriptor(_tree.GetRoot().Span, _tree.GetRoot().Kind);
        var state = new Compilation.IncrementalCompilationState();
        state.NodeInterestSymbolDescriptorsByOwner[_tree] = new() { [relative] = previousValue };
        state.SemanticDiagnosticsByRelativeOwner[_tree] = new() { [new(owner, 0, owner.Span.Length, owner.Kind)] = [] };
        compilation.InitializeIncrementalState(state);
        Assert.False(compilation.TryGetNodeInterestSymbolDescriptor(node, out var missing));
        Assert.Equal(default, missing);

        compilation.RegisterMatchedExecutableOwners(_tree, [new(previous, owner, owner)]);
        Assert.True(compilation.HasTransferredNodeInterestSymbolDescriptorForTesting(node));
        Assert.True(compilation.TryGetNodeInterestSymbolDescriptor(node, out var found));
        Assert.Equal(previousValue, found);
        Assert.True(compilation.TryGetSemanticDiagnosticDescriptors(method, out var empty));
        Assert.True(empty.IsEmpty);
        Assert.True(compilation.HasTransferredSemanticDiagnosticsForTesting(method));
        state.NodeInterestSymbolDescriptors[_tree] = new() { [key] = exact };
        Assert.True(compilation.TryGetNodeInterestSymbolDescriptor(node, out found));
        Assert.Equal(exact, found);
        compilation.StoreNodeInterestSymbolDescriptor(node, live);
        Assert.True(compilation.TryGetNodeInterestSymbolDescriptor(node, out found));
        Assert.Equal(live, found);
        Assert.True(compilation.HasTransferredNodeInterestSymbolDescriptorForTesting(node));
        compilation.InitializeIncrementalState(null);
        Assert.False(compilation.HasTransferredNodeInterestSymbolDescriptorForTesting(node));
        Assert.True(compilation.TryGetNodeInterestSymbolDescriptor(node, out found));
        Assert.Equal(live, found);
    }

    [Fact]
    public void ChangedOwnersAndTransferBlocksAreTreeLocal()
    {
        var other = SyntaxTree.ParseText("class C { func Run() { let x = 1 } }");
        var compilation = Compilation.Create("Owners", [_tree, other]);
        var node = Method(_tree);
        var owner = new Compilation.ExecutableOwnerDescriptor(node.Span, node.Kind);
        var change = new Compilation.OwnerRelativeTextChange(new TextSpan(1, 2), new TextSpan(1, 3), Compilation.OwnerRelativeChangeKind.BodyExpression);
        compilation.RegisterChangedExecutableOwnerDescriptors(_tree, [owner, owner]);
        compilation.RegisterExecutableOwnerChanges(_tree, ImmutableDictionary<Compilation.ExecutableOwnerDescriptor, Compilation.OwnerRelativeTextChange>.Empty.Add(owner, change));
        compilation.RegisterSemanticDiagnosticTransferBlocked(_tree);
        Assert.True(compilation.IsChangedExecutableOwner(node));
        Assert.Equal(owner, Assert.Single(compilation.GetChangedExecutableOwnerDescriptorsForTesting(_tree)));
        Assert.True(compilation.TryGetExecutableOwnerChange(node, out var current));
        Assert.Equal(change, current);
        Assert.True(compilation.IsSemanticDiagnosticTransferBlocked(_tree));
        Assert.False(compilation.IsChangedExecutableOwner(Method(other)));
        Assert.False(compilation.TryGetExecutableOwnerChange(Method(other), out _));
        Assert.False(compilation.IsSemanticDiagnosticTransferBlocked(other));
        compilation.RegisterChangedExecutableOwnerDescriptors(_tree, default);
        Assert.False(compilation.IsChangedExecutableOwner(node));
    }

    private static MethodDeclarationSyntax Method(SyntaxTree tree) =>
        tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
}
