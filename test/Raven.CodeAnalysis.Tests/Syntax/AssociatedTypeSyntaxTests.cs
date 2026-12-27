using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Syntax.Tests;

[Trait("Target", "Shared")]
[Trait("Layer", "syntax")]
public class AssociatedTypeSyntaxTests
{
    [Fact]
    public void RequirementAndQualifiedBindingPreserveSource()
    {
        const string text = """
            interface Source {
                type Item
            }
            struct Text : Source {
                type Example.Source::Item = string
            }
            """;
        var tree = SyntaxTree.ParseText(text);
        Assert.Empty(tree.GetDiagnostics());
        Assert.Equal(text, tree.GetRoot().ToFullString());
        var members = tree.GetRoot().DescendantNodes().OfType<AssociatedTypeMemberSyntax>().ToArray();
        Assert.Equal(2, members.Length);
        Assert.Equal("Item", Assert.IsType<IdentifierNameSyntax>(members[0].Name).Identifier.ValueText);
        Assert.Null(members[0].Target);
        var name = Assert.IsType<AssociatedTypeSyntax>(members[1].Name);
        Assert.Equal("Example.Source", name.Receiver.ToString());
        Assert.Equal("Item", name.Member.ValueText);
        Assert.Equal("string", members[1].Target!.ToString());
    }

    [Fact]
    public void CallbackParameterCanUseAnAssociatedType()
    {
        const string text = "func Filter<T>(predicate: (T::Item) -> bool) { }";
        var tree = SyntaxTree.ParseText(text);
        Assert.Empty(tree.GetDiagnostics());
        Assert.Equal(text, tree.GetRoot().ToFullString());
        var projection = Assert.Single(tree.GetRoot().DescendantNodes().OfType<AssociatedTypeSyntax>());
        Assert.Equal("Item", projection.Member.ValueText);
    }

    [Theory]
    [InlineData("T::Item", false)]
    [InlineData("<T as Contracts.Source>::Item", true)]
    public void ProjectedElementPreservesReceiverMemberAndArraySuffix(string text, bool qualified)
    {
        var source = $"func Read<T>() -> Box<{text}[]> {{ }}";
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        Assert.Equal(source, tree.GetRoot().ToFullString());
        var array = Assert.Single(tree.GetRoot().DescendantNodes().OfType<ArrayTypeSyntax>());
        var projection = Assert.IsType<AssociatedTypeSyntax>(array.ElementType);
        Assert.Equal("Item", projection.Member.ValueText);
        if (qualified)
        {
            var receiver = Assert.IsType<QualifiedProjectionReceiverSyntax>(projection.Receiver);
            Assert.Equal("Contracts.Source", receiver.Owner.ToString());
            Assert.Equal("T", receiver.Receiver.Identifier.ValueText);
        }
        else
        {
            Assert.Equal("T", Assert.IsType<IdentifierNameSyntax>(projection.Receiver).Identifier.ValueText);
        }
    }
}
