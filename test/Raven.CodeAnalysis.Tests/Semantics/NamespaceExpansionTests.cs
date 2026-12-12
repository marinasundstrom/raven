using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class NamespaceExpansionTests
{
    [Theory]
    [InlineData("Generate! { Id }", typeof(FreestandingMacroExpressionSyntax))]
    [InlineData("component! Foo(x: int) { render x }", typeof(FreestandingMacroDeclarationSyntax))]
    [InlineData("class Model { Generate! { Id } }", typeof(FreestandingMacroMemberDeclarationSyntax))]
    public void ReplacesOnlyTheInvocationInSourceOrder(string text, Type kind)
    {
        var root = SyntaxTree.ParseText(text + "\nclass Existing {}").GetRoot();
        SyntaxNode container = kind == typeof(FreestandingMacroMemberDeclarationSyntax) ? root.Members[0] : root;
        var generated = Generated();
        var source = new Source(FreestandingMacroExpansionResult.FromMembers(generated));
        using var cancellation = new CancellationTokenSource();
        var sequence = NamespaceExpansion.Enumerate(source, container, cancellation.Token);
        Assert.Empty(source.Requests);

        var actual = sequence.ToArray();
        Assert.Same(root.SyntaxTree, Assert.Single(source.Requests));
        Assert.IsType(kind, source.Invocation);
        Assert.Equal(cancellation.Token, source.Token);
        var expected = container.ChildNodes().SelectMany<SyntaxNode, SyntaxNode>(node =>
            node is GlobalStatementSyntax || node.GetType() == kind ? generated.AsEnumerable() : [node]);
        Assert.Equal(expected, actual);
    }

    [Theory]
    [InlineData("missing")]
    [InlineData("empty")]
    [InlineData("expression")]
    [InlineData("single")]
    [InlineData("remove")]
    public void DistinguishesEmptyListsFromMissingAndNonMemberResults(string shape)
    {
        var root = SyntaxTree.ParseText("Generate! { Id }").GetRoot();
        var original = Assert.Single(root.Members);
        var single = Generated()[0];
        var source = new Source(shape switch
        {
            "empty" => FreestandingMacroExpansionResult.Empty,
            "expression" => FreestandingMacroExpansionResult.FromExpression(
                root.DescendantNodes().OfType<FreestandingMacroExpressionSyntax>().Single()),
            "single" => FreestandingMacroExpansionResult.FromNode(single),
            "remove" => FreestandingMacroExpansionResult.FromMembers(ImmutableArray<MemberDeclarationSyntax>.Empty),
            _ => null
        });

        var actual = NamespaceExpansion.Enumerate(source, root, default);
        if (shape == "remove")
            Assert.Empty(actual);
        else if (shape == "single")
            Assert.Same(single, Assert.Single(actual));
        else
        {
            var preserved = Assert.Single(actual);
            Assert.Equal(original, preserved);
            Assert.Same(root.SyntaxTree, preserved.SyntaxTree);
        }
    }

    [Fact]
    public void NestedInvocationsAreNotExpanded()
    {
        var root = SyntaxTree.ParseText("func Pick() => nested!(1)").GetRoot();
        var source = new Source(null);
        Assert.Equal(root.ChildNodes(), NamespaceExpansion.Enumerate(source, root, default));
        Assert.Null(source.Invocation);
    }

    [Fact]
    public void CancellationPrecedesModelLookup()
    {
        var source = new Source(null);
        var root = SyntaxTree.ParseText("").GetRoot();
        var token = new CancellationToken(true);
        var sequence = NamespaceExpansion.Enumerate(source, root, token);
        Assert.Equal(token, Assert.Throws<OperationCanceledException>(() => sequence.ToArray()).CancellationToken);
        Assert.Empty(source.Requests);
    }

    [Fact]
    public void CancellationInterruptsOneGeneratedList()
    {
        var root = SyntaxTree.ParseText("Generate! { Id }").GetRoot();
        var source = new Source(FreestandingMacroExpansionResult.FromMembers(Generated()));
        using var cancellation = new CancellationTokenSource();
        using var iterator = NamespaceExpansion.Enumerate(source, root, cancellation.Token).GetEnumerator();
        Assert.True(iterator.MoveNext());
        cancellation.Cancel();
        Assert.Equal(cancellation.Token, Assert.Throws<OperationCanceledException>(() => iterator.MoveNext()).CancellationToken);
    }

    private static ImmutableArray<MemberDeclarationSyntax> Generated()
        => SyntaxTree.ParseText("class First {}\nclass Second {}").GetRoot().Members.ToImmutableArray();

    private sealed class Source(FreestandingMacroExpansionResult? result) : NamespaceExpansionSource, NamespaceMacroModel
    {
        public List<SyntaxTree> Requests { get; } = [];
        public SyntaxNode? Invocation { get; private set; }
        public CancellationToken Token { get; private set; }

        public NamespaceMacroModel GetNamespaceMacroModel(SyntaxTree tree)
        {
            Requests.Add(tree);
            return this;
        }

        public FreestandingMacroExpansionResult? GetMacroExpansion(FreestandingMacroMemberDeclarationSyntax member, CancellationToken cancellationToken)
            => Expand(member, cancellationToken);

        public FreestandingMacroExpansionResult? GetMacroExpansion(FreestandingMacroDeclarationSyntax declaration, CancellationToken cancellationToken)
            => Expand(declaration, cancellationToken);

        public FreestandingMacroExpansionResult? GetMacroExpansion(FreestandingMacroExpressionSyntax expression, CancellationToken cancellationToken)
            => Expand(expression, cancellationToken);

        private FreestandingMacroExpansionResult? Expand(SyntaxNode node, CancellationToken token)
        {
            Assert.Null(Invocation);
            Invocation = node;
            Token = token;
            return result;
        }
    }
}
