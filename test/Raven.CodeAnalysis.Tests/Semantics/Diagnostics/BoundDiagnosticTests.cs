using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class BoundDiagnosticTests
{
    [Fact]
    public void ClearingAnOwnerPreservesOtherTreesAndUnrelatedSpans()
    {
        const string source = "class C { func A() {}\n func B() {} }";
        var tree = SyntaxTree.ParseText(source);
        var other = SyntaxTree.ParseText(source);
        var model = new SemanticModel(Compilation.Create("Cache", [tree, other]), tree);
        var methods = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().ToArray();
        var foreign = other.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().First();
        var first = methods[0];
        var second = methods[1];
        ImmutableArray<Diagnostic> stored = [Create(second)];
        model.StoreBoundDiagnostics(first, []);
        model.StoreBoundDiagnostics(second, stored);
        model.StoreBoundDiagnostics(foreign, []);
        Assert.True(model.TryGetCachedBoundDiagnostics(first, out var empty));
        Assert.True(empty.IsEmpty);
        model.ClearBoundDiagnostics(first.Span);
        Assert.False(model.TryGetCachedBoundDiagnostics(first, out var missing));
        Assert.True(missing.IsDefault);
        Assert.True(model.TryGetCachedBoundDiagnostics(second, out var retained));
        Assert.True(stored == retained);
        Assert.True(model.TryGetCachedBoundDiagnostics(foreign, out _));
        model.RemoveBoundDiagnostics(second);
        Assert.False(model.TryGetCachedBoundDiagnostics(second, out _));
    }

    [Fact]
    public void RunnableFileGroupsAllLocalDiagnosticsUnderTheRoot()
    {
        const string source = "let x = Missing()\nfunc Nested() { Other() }";
        var root = SyntaxTree.ParseText(source).GetRoot();
        var calls = root.DescendantNodes().OfType<InvocationExpressionSyntax>().ToArray();
        Assert.Equal(2, calls.Length);
        var groups = Capture(root, true, [Create(calls[0]), Create(SyntaxTree.ParseText(source).GetRoot()), Create(calls[1])]);
        Assert.Same(root, Assert.Single(groups).Key);
        Assert.Equal(calls.Select(call => call.Span.Start - root.Span.Start), groups[root].Select(item => item.RelativeStart));
    }

    [Fact]
    public void NestedFunctionsUseTheirOwnLocationsAndPreserveEmptyOuterResults()
    {
        var root = SyntaxTree.ParseText("func Outer() {\n func Inner() { Missing() }\n}").GetRoot();
        var functions = root.DescendantNodes().OfType<FunctionStatementSyntax>().ToArray();
        var call = root.DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var groups = Capture(root, false, [Create(call)]);
        Assert.Equal(2, groups.Count);
        Assert.Empty(groups[functions[0]]);
        Assert.Empty(DiagnosticOwners.Restore(functions[0], groups[functions[0]], default));
        var descriptor = Assert.Single(groups[functions[1]]);
        Assert.Equal(call.Span.Start - functions[1].Span.Start, descriptor.RelativeStart);
    }

    [Fact]
    public void MacroBodyBelongsToTheMacroInsteadOfItsContainingFile()
    {
        var root = SyntaxTree.ParseText("macro First() -> int => 1\nmacro Second() -> int => 2").GetRoot();
        var macros = root.DescendantNodes().OfType<MacroDeclarationSyntax>().ToArray();
        var value = root.DescendantNodes().OfType<LiteralExpressionSyntax>().Last();
        Assert.Equal(macros[1], IncrementalExecutableOwnerAnalyzer.FindSyntaxOwner(value));
        var groups = Capture(root, false, [Create(value)]);
        Assert.Empty(groups[macros[0]]);
        Assert.Single(groups[macros[1]]);
    }

    [Fact]
    public void RestoringAnOwnerAfterItMovesPreservesDiagnosticDetails()
    {
        const string source = "class C { func Test() { Missing() } }";
        var root = SyntaxTree.ParseText(source).GetRoot();
        var method = root.DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var call = root.DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var diagnostic = Create(call);
        var descriptors = Capture(root, false, [diagnostic])[method];
        diagnostic.GetMessageArgs()[0] = "changed";
        var moved = SyntaxTree.ParseText("\n\n" + source);
        var movedMethod = moved.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var movedCall = moved.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var restored = Assert.Single(DiagnosticOwners.Restore(movedMethod, descriptors, default));
        Assert.Same(moved, restored.Location.SourceTree);
        Assert.Equal(movedCall.Span, restored.Location.SourceSpan);
        Assert.Same(diagnostic.Descriptor, restored.Descriptor);
        Assert.Equal("missing", Assert.Single(restored.GetMessageArgs()));
        Assert.True(restored.IsSuppressed);
        Assert.Equal(DiagnosticSeverity.Error, restored.Severity);
        Assert.Equal("value", restored.Properties["key"]);
        Assert.Throws<OperationCanceledException>(() => DiagnosticOwners.Restore(movedMethod, descriptors, new CancellationToken(true)));
    }

    private static Dictionary<SyntaxNode, ImmutableArray<SemanticDiagnosticDescriptor>> Capture(
        SyntaxNode root, bool runnableFile, ImmutableArray<Diagnostic> diagnostics)
    {
        var groups = new Dictionary<SyntaxNode, ImmutableArray<SemanticDiagnosticDescriptor>>();
        DiagnosticOwners.Store(root, runnableFile, diagnostics, groups.Add);
        return groups;
    }

    private static Diagnostic Create(SyntaxNode node) =>
        new(DiagnosticDescriptor.Create("D1", "title", null, "", "{0}", "test", DiagnosticSeverity.Warning),
            node.GetLocation(), ["missing"], DiagnosticSeverity.Error, true, ImmutableDictionary<string, string?>.Empty.Add("key", "value"));
}
