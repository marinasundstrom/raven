using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Binding = Raven.CodeAnalysis.TopLevelStatementBinding;
using Services = Raven.CodeAnalysis.TopLevelStatementServices;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class TopLevelStatementBindingTests
{
    [Theory]
    [InlineData(true, "2", SpecialType.None, true)]
    [InlineData(false, "2", SpecialType.None, false)]
    [InlineData(true, "2", SpecialType.System_Unit, false)]
    [InlineData(true, "2", SpecialType.System_Void, false)]
    [InlineData(true, "let x = 2", SpecialType.None, false)]
    public void OnlyFinalSubmissionValueIsCaptured(bool submission, string last, SpecialType special, bool capture)
    {
        var host = new Host(submission, special);
        var block = Binding.Bind(host, Parse($"1\n{last}"));
        var statements = block.Statements.ToArray();
        Assert.Equal(2, statements.Length);
        Assert.Empty(block.LocalsToDispose);
        Assert.Same(host.Bound[0], statements[0]);
        Assert.Equal(capture ? 1 : 0, host.UnitRequests);
        if (!capture)
        {
            Assert.Same(host.Bound[1], statements[1]);
            return;
        }

        var assignment = Assert.IsType<BoundLocalAssignmentExpression>(
            Assert.IsType<BoundExpressionStatement>(statements[1]).Expression);
        var result = Assert.IsType<SubmissionResultSymbol>(assignment.Local);
        Assert.Same(host.MainMethod, result.ContainingSymbol);
        Assert.Same(result, assignment.LocalAccess.Local);
        Assert.Same(host.Bound[1].Expression, assignment.Right);
        Assert.Same(assignment.Right.Type, result.Type);
        Assert.Same(host.Unit, assignment.Type);
    }

    [Fact]
    public void TypelessNamespaceDoesNotBecomeASubmissionResult()
    {
        var host = new Host(true) { Expression = new BoundNamespaceExpression(Make<NamespaceSymbol>(SymbolKind.Namespace, "Example")) };
        var block = Binding.Bind(host, Parse("Example"));
        Assert.Same(host.Bound[0], Assert.Single(block.Statements));
        Assert.Equal(0, host.UnitRequests);
    }

    [Fact]
    public void EmptySubmissionHasNoResult()
    {
        var host = new Host(true);
        var block = Binding.Bind(host, []);
        Assert.Empty(block.Statements);
        Assert.Empty(block.LocalsToDispose);
        Assert.Equal(0, host.UnitRequests);
    }

    [Fact]
    public void ResolvesOnlyUnscopedResourcesAfterBindingInSourceOrder()
    {
        var host = new Host(false);
        var statements = Parse("""
            use first = Open()
            func Open() {}
            use scopedItem = Open() in { }
            use missing = Open()
            use last = Open()
            """);
        var block = Binding.Bind(host, statements);
        Assert.Equal(["infer", "declare", "bind", "function", "bind", "bind", "bind",
            "first", "missing", "last"], host.Events);
        Assert.Equal(["first", "last"], block.LocalsToDispose.Select(local => local.Name));
        Assert.Equal<BoundStatement>(host.Bound, block.Statements);
    }

    private static GlobalStatementSyntax[] Parse(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.DoesNotContain(tree.GetDiagnostics(), item => item.Severity == DiagnosticSeverity.Error);
        return tree.GetRoot().Members.OfType<GlobalStatementSyntax>().ToArray();
    }

    private sealed class Host(bool submission, SpecialType special = SpecialType.None) : Services
    {
        public BoundExpression? Expression { get; init; }
        public List<string> Events { get; } = [];
        public List<BoundExpressionStatement> Bound { get; } = [];
        public bool IsSubmission => submission;
        public MethodSymbol MainMethod { get; } = Make<MethodSymbol>(SymbolKind.Method, "Main");
        public TypeSymbol Unit { get; } = Named("Core", "Unit");
        public int UnitRequests { get; private set; }

        public TypeSymbol UnitType
        {
            get
            {
                UnitRequests++;
                return Unit;
            }
        }

        public void ApplyInferredTopLevelReturnTypes(IReadOnlyList<GlobalStatementSyntax> statements)
            => Events.Add("infer");

        public void DeclareGlobalFunctions(IEnumerable<GlobalStatementSyntax> statements)
            => Events.Add("declare");

        public BoundStatement BindStatement(StatementSyntax statement)
        {
            Events.Add(statement is FunctionStatementSyntax ? "function" : "bind");
            var type = Named("Core", "Item");
            Set(type, "get_SpecialType", special);
            var bound = new BoundExpressionStatement(Expression ?? new BoundTypeExpression(type));
            Bound.Add(bound);
            return bound;
        }

        public LocalSymbol? GetDeclaredLocal(VariableDeclaratorSyntax declarator)
        {
            var name = declarator.Identifier.ValueText;
            Events.Add(name);
            return name == "missing" ? null : Make<LocalSymbol>(SymbolKind.Local, name);
        }
    }
}
