using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearBodyStatementTests
{
    private readonly NamedTypeSymbol _type = Named("Core", "Value");

    [Fact]
    public void ParenthesesInsideConversionCannotHideAReturn()
    {
        var value = new BoundDefaultValueExpression(_type);
        var returned = new BoundReturnExpression(value, _type);
        var converted = new BoundConversionExpression(new BoundParenthesizedExpression(returned),
            _type, new Conversion(isImplicit: true, isIdentity: true));
        var discarded = new BoundExpressionStatement(new BoundRequiredResultExpression(converted));
        var trailing = new BoundExpressionStatement(value);

        var exit = LinearBodyStatements.FirstExit([discarded, trailing]);
        Assert.Same(value, Assert.IsType<BoundReturnStatement>(exit).Expression);
        Assert.Same(value, Assert.IsType<BoundReturnStatement>(Assert.Single(LinearBodyStatements.Flatten(discarded))).Expression);
        Assert.Null(LinearBodyStatements.FirstExit([trailing, discarded]));
    }

    [Fact]
    public void DiscardingAValueRetainsAnExecutableConversion()
    {
        var converted = new BoundConversionExpression(new BoundDefaultValueExpression(_type),
            _type, new Conversion(isImplicit: true, isReference: true));
        var wrapped = new BoundExpressionStatement(new BoundParenthesizedExpression(converted));
        var normalized = Assert.IsType<BoundExpressionStatement>(LinearBodyStatements.Normalize(wrapped));
        Assert.Same(converted, normalized.Expression);
        Assert.Same(normalized, LinearBodyStatements.Normalize(normalized));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BranchesCanReachLocalLabelsInEitherDirection(bool conditional)
    {
        var label = Label("inside");
        var value = new BoundDefaultValueExpression(_type);
        var trailing = new BoundExpressionStatement(value);
        var marker = new BoundLabeledStatement(label, trailing);
        BoundStatement branch = conditional ? new BoundConditionalGotoStatement(label, value, true) : new BoundGotoStatement(label);
        Assert.Null(LinearBodyStatements.FirstExit([branch, marker, trailing]));
        Assert.Null(LinearBodyStatements.FirstExit([marker, branch, trailing]));
        Assert.Same(branch, LinearBodyStatements.FirstExit([branch, trailing]));
        Assert.Equal([marker, trailing], LinearBodyStatements.Flatten(marker));
    }

    [Fact]
    public void NestedInitializerReportsFirstExternalTransferInSourceOrder()
    {
        var value = new BoundDefaultValueExpression(_type);
        var trailing = new BoundExpressionStatement(value);
        var jump = new BoundGotoStatement(Label("outside"));
        var condition = new BoundIfStatement(value, trailing, new BoundBlockStatement([jump]));
        var initializer = new BoundBlockExpression([condition, trailing], _type);
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, initializer)]);

        Assert.Same(jump, LinearBodyStatements.FirstExit([declaration, new BoundReturnStatement(value), trailing]));
        var flattened = LinearBodyStatements.Flatten(declaration).ToArray();
        Assert.Equal(2, flattened.Length);
        Assert.Same(condition, flattened[0]);
        var variable = Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(flattened[1]).Declarators);
        Assert.Same(local, variable.Local);
        Assert.Same(value, variable.Initializer);
    }

    [Fact]
    public void CleanupAndUsingScopesRemainIntact()
    {
        var resource = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var returned = new BoundReturnStatement(new BoundDefaultValueExpression(_type));
        var abrupt = new BoundBlockExpression([returned], _type, [resource]);
        var preserved = Assert.IsType<BoundBlockStatement>(
            Assert.Single(LinearBodyStatements.Flatten(new BoundExpressionStatement(abrupt))));
        Assert.Same(resource, Assert.Single(preserved.LocalsToDispose));
        Assert.Same(returned, Assert.Single(preserved.Statements));

        var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(resource, abrupt)], isUsing: true);
        Assert.Same(declaration, Assert.Single(LinearBodyStatements.Flatten(declaration)));
    }

    private static LabelSymbol Label(string name)
    {
        var label = Make<LabelSymbol>(SymbolKind.Label, name);
        Set(label, "get_Locations", ImmutableArray<Location>.Empty);
        Set(label, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        return label;
    }
}
