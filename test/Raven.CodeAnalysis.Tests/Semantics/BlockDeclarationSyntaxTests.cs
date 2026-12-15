using Raven.CodeAnalysis.Syntax;

using Declarations = Raven.CodeAnalysis.BlockDeclarationSyntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class BlockDeclarationSyntaxTests
{
    [Theory]
    [InlineData("if let item: string = input { }", typeof(IfPatternStatementSyntax))]
    [InlineData("if input is string item { }", typeof(IfStatementSyntax))]
    [InlineData("let result = input is string item", typeof(IsPatternExpressionSyntax))]
    [InlineData("while val item = input { break }", typeof(WhilePatternStatementSyntax))]
    [InlineData("for let (item, other) in pairs { }", typeof(ForStatementSyntax))]
    [InlineData("let result = [for let (item, other) in pairs => item]", typeof(CollectionExpressionSyntax))]
    [InlineData("let result = [for let (item, other) in pairs => item: other]", typeof(CollectionExpressionSyntax))]
    [InlineData("let result = match input { string item => item; _ => null }", typeof(MatchExpressionSyntax))]
    [InlineData("match input { string item => Print(item); _ => Print(input); }", typeof(MatchStatementSyntax))]
    public void PatternOwnerAlsoDefinesScope(string source, Type expected)
    {
        var designation = Item(source);
        var owner = Declarations.GetBindingOwner(designation);
        Assert.IsType(expected, owner);
        Assert.Same(owner, Declarations.GetLexicalScope(designation));
        Assert.False(Declarations.IsExistingTarget(designation));
    }

    [Theory]
    [InlineData("let")]
    [InlineData("val")]
    [InlineData("var")]
    public void DeconstructionBindsAtStatementButVariablesBelongToBlock(string keyword)
    {
        var designation = Item($"func Read() {{ {keyword} (item, other) = pair }}");
        var owner = Assert.IsType<PatternDeclarationAssignmentStatementSyntax>(Declarations.GetBindingOwner(designation));
        Assert.False(Declarations.IsExistingTarget(designation));
        Assert.Same(owner.Parent, Declarations.GetLexicalScope(designation));
        Assert.IsType<BlockStatementSyntax>(owner.Parent);
    }

    [Theory]
    [InlineData("(item, other) = pair")]
    [InlineData("[item, other] = pair")]
    public void AssignmentTargetsDoNotDeclareNewLocals(string source)
    {
        var designation = Item($"func Read() {{ {source} }}");
        Assert.True(Declarations.IsExistingTarget(designation));
        Assert.IsType<AssignmentStatementSyntax>(Declarations.GetBindingOwner(designation));
    }

    [Fact]
    public void OrdinaryLocalsBelongToNearestBlockOrCompilationUnit()
    {
        var root = Parse("let outer = 1\nfunc Read() { let inner = 2 }");
        var locals = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
        Assert.Same(root, Declarations.GetLexicalScope(locals[0]));
        Assert.Same(locals[1].FirstAncestorOrSelf<BlockStatementSyntax>(), Declarations.GetLexicalScope(locals[1]));
    }

    [Fact]
    public void ResourceAndBodyShareTheExplicitUseScope()
    {
        var root = Parse("""
            func Read() {
                use outer = Open()
                use item = Open() in {
                    let value = item
                }
            }
            """);
        var locals = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
        Assert.Equal(3, locals.Length);
        var body = root.DescendantNodes().OfType<InBlockClauseSyntax>().Single().Block;
        foreach (var local in locals.Skip(1))
        {
            var owner = Assert.IsType<BlockStatementSyntax>(Declarations.GetLexicalScope(local));
            Assert.Same(body.SyntaxTree, owner.SyntaxTree);
            Assert.Equal(body.Span, owner.Span);
        }
        Assert.NotEqual(body.Span, Declarations.GetLexicalScope(locals[0]).Span);
    }

    private static SingleVariableDesignationSyntax Item(string source)
        => Parse(source).DescendantNodes().OfType<SingleVariableDesignationSyntax>()
            .Single(node => node.Identifier.ValueText == "item");

    private static CompilationUnitSyntax Parse(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.DoesNotContain(tree.GetDiagnostics(), item => item.Severity == DiagnosticSeverity.Error);
        return tree.GetRoot();
    }
}
