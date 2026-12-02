namespace Raven.CodeAnalysis.Syntax.Tests;

[Trait("Target", "Shared")]
public sealed class SyntaxListContractTests
{
    [Fact]
    public void EqualityPreservesIdentityAndNullableValueSemantics()
    {
        var empty = default(SyntaxList<BlockSyntax>);
        var value = empty.Add(SyntaxFactory.Block());
        var other = empty.Add(SyntaxFactory.Block());
        var equatable = Assert.IsAssignableFrom<IEquatable<SyntaxList<BlockSyntax>>>(value);
        Assert.True(equatable.Equals(value));
        Assert.False(equatable.Equals(other));

        SyntaxList<BlockSyntax>?[] values = [null, empty, value, value, other];
        foreach (var left in values)
        {
            foreach (var right in values)
            {
                var expected = object.Equals(left, right);
                Assert.Equal(expected, left == right);
                Assert.Equal(!expected, left != right);
                if (left.HasValue)
                {
                    Assert.Equal(expected, left.Value == right);
                    Assert.Equal(!expected, left.Value != right);
                }
            }
        }
    }

    [Fact]
    public void DefaultValue_IsAnEmptyMutableValue()
    {
        var list = default(SyntaxList<BlockSyntax>);
        var block = SyntaxFactory.Block();

        Assert.Empty(list);
        Assert.Equal(0, list.Count);
        Assert.Equal(default, list.Span);
        Assert.Equal(default, list.FullSpan);

        var withBlock = list.Add(block);
        Assert.Single(withBlock);
        Assert.Null(withBlock[0].Parent);
        Assert.Equal(block, withBlock[0]);

        var emptyAgain = withBlock.Remove(block);
        Assert.Empty(emptyAgain);
    }

    [Fact]
    public void ChildList_ReusesProjectedChildrenWithCorrectOwnership()
    {
        var tree = SyntaxTree.ParseText("func Main() {}");
        var root = tree.GetRoot();
        var childList = root.ChildNodesAndTokens();

        var firstEnumeration = childList.ToArray();
        var secondEnumeration = childList.ToArray();

        Assert.NotEmpty(firstEnumeration);
        Assert.Equal(firstEnumeration.Length, secondEnumeration.Length);
        Assert.All(firstEnumeration, child => Assert.Same(root, child.Parent));
        Assert.All(
            firstEnumeration.Zip(secondEnumeration),
            pair => Assert.Same(pair.First, pair.Second));
    }

    [Fact]
    public void ReflectedNodeProperties_CacheMaterializedGroupsAndSlots()
    {
        var root = SyntaxTree.ParseText("func Main() {}").GetRoot();
        var properties = root.GetChildrenGroupedByProperty();

        var firstGroups = properties.Properties;
        var secondGroups = properties.Properties;

        Assert.Same(firstGroups, secondGroups);
        Assert.True(properties.SlotCount > 0);
        Assert.Same(properties[0], properties[0]);
    }
}
