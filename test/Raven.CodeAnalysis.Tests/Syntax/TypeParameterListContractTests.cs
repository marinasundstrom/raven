using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class TypeParameterListContractTests
{
    [Fact]
    public void FactoryWithoutConstraintsExposesAnEmptyList()
    {
        var parameter = SyntaxFactory.TypeParameter(SyntaxList<AttributeListSyntax>.Empty, SyntaxFactory.Identifier("T"));

        Assert.Empty(parameter.Constraints);
        Assert.Equal(0, parameter.Constraints.SeparatorCount);
        Assert.Same(parameter, parameter.WithIdentifier(parameter.Identifier));
    }

    [Fact]
    public void RemovingConstraintsLeavesTheOriginalListIntact()
    {
        var root = SyntaxTree.ParseText("class Box<T: A> {}").GetRoot();
        var parameter = root.DescendantNodes().OfType<TypeParameterSyntax>().Single();
        var constraint = Assert.Single(parameter.Constraints);
        var updated = parameter.WithConstraints(null);

        Assert.Empty(updated.Constraints);
        Assert.Same(updated, updated.WithConstraints(null));
        Assert.Same(parameter, constraint.Parent);
        Assert.Equal(constraint.Span, Assert.Single(parameter.Constraints).Span);
        Assert.Equal("T", updated.Identifier.Text);
    }
}
